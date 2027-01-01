{-| Navigation, refactors and import-source commands.

    These handlers are registered beside the original ones.  They read the
    current buffer, so they work from the last successful parse when the
    buffer currently has a syntax error.
-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

module Dhall.LSP.Features (featureHandlers) where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Control.Lens (toListOf, universeOf, use, (^.))
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (throwE)
import Data.Foldable (toList)
import Data.IORef (modifyIORef', readIORef)
import Data.List (foldl', maximumBy, sortOn)
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe, maybeToList)
import Data.Ord (Down (..), comparing)
#if !MIN_VERSION_lsp_types(2,2,0)
import Data.Row (Label (..), Rec, type (.==), (.==))
#endif
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import System.Directory
    ( XdgDirectory (..)
    , createDirectoryIfMissing
    , doesFileExist
    , getXdgDirectory
    , listDirectory
    )
import System.FilePath (normalise, (</>))
import Dhall (EvaluateSettings)
import Dhall.Core
    ( Binding (..)
    , Expr
    , FieldSelection (..)
    , FilePrefix (..)
    , FunctionBinding (..)
    , freeIn
    , wrapInLets
    , Import (..)
    , ImportHashed (..)
    , ImportMode (..)
    , ImportType (..)
    , RecordField (..)
    , Var (..)
    )
import Dhall.Scope
    ( NameDecl (..)
    , ScopeFragment (..)
    , ScopeKind (..)
    , makeSrcForLabel
    , scopeFragments
    )
import Dhall.Parser (ParserImplementation (..), Src (..))
import Language.LSP.Protocol.Lens hiding (length)
import Language.LSP.Protocol.Message
import Language.LSP.Protocol.Types hiding (Range (..))
import Language.LSP.Server (Handlers)

import Dhall.LSP.Backend.Formatting (cseOptionsFromServerConfig)
import Dhall.LSP.Backend.Dhall
    ( FileIdentifier
    , childImport
    , fileIdentifierFromChained
    , identifierChained
    , localImportPath
    , parse
    )
import Dhall.LSP.Backend.Remap (Remap (..), remapBetween)
import Dhall.LSP.Backend.Rename (renameEdits)
import Dhall.LSP.Backend.Typing (splitMultiLetSrc)
import Dhall.LSP.Backend.Diagnostics
    ( Diagnosis (Diagnosis)
    , Range (..)
    , explain
    , positionToOffset
    , characterRangeToUtf16
    , exactRangeFromDhall
    , tightRangeFromDhall
    , parserRangeToCharacter
    , utf16PositionToCharacter
    , utf16RangeToCharacter
    )
import Dhall.LSP.Backend.Linting
    ( deleteLetRange
    , exprEnd
    , exprStart
    , letChains
    , letKeyword
    , unusedBindingEdits
    )
import qualified Dhall.LSP.Backend.Linting as Linting
import Dhall.LSP.Handlers
    ( askParserImplementation
    , fileIdentifierFromUri
    , fileName
    , filesChanged
    , handleErrorWithDefault
    , liftLSP
    , parseDoc
    , rangeToJSON
    , readUri
    , renderDecoded
    , textInRange
    , tryReadUri
    )
import Dhall.LSP.State

import qualified Data.Aeson as Aeson
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import qualified Text.Megaparsec.Pos as Pos
import qualified Data.Text.IO as Text.IO
import qualified Dhall.Core as Core
import qualified Dhall.Import as Import
import qualified Dhall.Map as DMap
import qualified Language.LSP.Protocol.Types as J
import qualified Language.LSP.Server as LSP

featureHandlers :: EvaluateSettings -> Handlers HandlerM
featureHandlers evalSettings = mconcat
    [ definitionHandler
    , referencesHandler
    , highlightHandler
    , renameHandler
    , symbolsHandler
    , foldingHandler
    , semanticTokensHandler
    , codeActionHandler evalSettings
    , watchedFilesHandler evalSettings
    , importSourceHandler
    ]

posOf :: Text -> J.Position -> (Int, Int)
posOf txt J.Position { _line, _character } =
    utf16PositionToCharacter txt (fromIntegral _line, fromIntegral _character)

srcContains :: Text -> Src -> (Int, Int) -> Bool
srcContains txt src (row, col) =
    let Range left right = exactRangeFromDhall txt src
    in left <= (row, col) && (row, col) <= right

srcToRange :: Text -> Src -> J.Range
srcToRange txt = rangeToJSON . characterRangeToUtf16 txt . exactRangeFromDhall txt

sites :: ParserImplementation -> Text -> [ScopeFragment Import]
sites backend txt =
    case parse backend txt of
        Right expr -> scopeFragments expr
        Left _ -> []

-- | Text whose names match the request, and how its positions relate to the
--   buffer's.
--
--   A syntax error has no names.  Use the last buffer that parsed, and carry
--   positions across the edit.  Rename keeps using the current buffer, because
--   its edits have to land on the text the editor has now.
sourceForNav :: J.Uri -> Text -> HandlerM (Text, Remap)
sourceForNav uri_ current = do
    parsedCurrent <- parseDoc current
    navigated <- case parsedCurrent of
        Right _ ->
            return current
        Left _ -> do
            docs <- use documents
            snap <- liftIO (lookupDocument docs uri_)
            return (fromMaybe current (snap >>= snapLastGood))
    return (navigated, remapBetween navigated current)

-- | Where a span of the navigation text is in the buffer now, if it survived.
currentRange :: Text -> Text -> Remap -> Src -> Maybe J.Range
currentRange nav current Remap{ toCurrent } src =
    rangeToJSON . characterRangeToUtf16 current <$> toCurrent (exactRangeFromDhall nav src)

declAt :: Text -> [ScopeFragment a] -> (Int, Int) -> Maybe NameDecl
declAt txt fragments pos = foldr pick Nothing fragments
  where
    pick (ScopeFragment src (NameUse decl)) acc
        | srcContains txt src pos = Just decl
        | otherwise = acc
    pick (ScopeFragment src (NameDeclaration decl)) acc
        | srcContains txt src pos = Just decl
        | otherwise = acc
    pick _ acc = acc

-- | The token under the cursor in the last good parse is still the same text
--   at the remapped span.  A changed token such as @xlong@ is not a use of @x@.
tokenSurvived :: Text -> Text -> Remap -> (Int, Int) -> Bool
tokenSurvived nav current Remap{ toCurrent } earlier
    | nav == current =
        True
    | otherwise =
        case [ src | ScopeFragment src _ <- sitesOf nav, srcContains nav src earlier ] of
            [] ->
                True
            src : _ ->
                case toCurrent (exactRangeFromDhall nav src) of
                    Nothing ->
                        False
                    Just now ->
                        slice nav (exactRangeFromDhall nav src)
                            == slice current now
  where
    sitesOf navigated =
        case parse HappyParser navigated of
            Right expr -> scopeFragments expr
            Left _ ->
                case parse MegaparsecParser navigated of
                    Right expr -> scopeFragments expr
                    Left _ -> []
    slice navigated (Range startPos endPos) =
        let startOff = positionToOffset navigated startPos
            endOff = positionToOffset navigated endPos
        in Text.take (endOff - startOff) (Text.drop startOff navigated)

sameDecl :: NameDecl -> ScopeFragment a -> Bool
sameDecl wanted (ScopeFragment _ (NameUse decl)) = decl == wanted
sameDecl wanted (ScopeFragment _ (NameDeclaration decl)) = decl == wanted
sameDecl _ _ = False

declSrc :: NameDecl -> Src
declSrc (NameDecl src _ _) = src

syntheticDecl :: NameDecl -> Bool
syntheticDecl (NameDecl Src { srcStart } _ _) =
    Pos.sourceName srcStart == "<synthetic>"
        || Pos.sourceName srcStart == "<binder>"

locationOf :: J.Uri -> Text -> Src -> J.Location
locationOf docUri txt src = J.Location { _uri = docUri, _range = srcToRange txt src }

definitionHandler :: Handlers HandlerM
definitionHandler =
    LSP.requestHandler SMethod_TextDocumentDefinition \request respond ->
        handleErrorWithDefault respond (InR (InR J.Null)) do
            let docUri = request ^. params . textDocument . uri
            current <- readUri docUri
            (txt, remap) <- sourceForNav docUri current
            let pos = posOf current (request ^. params . position)
            backend <- askParserImplementation
            parsed <- parseDoc txt
            case toEarlier remap pos of
                Nothing ->
                    respond (Right (InR (InR J.Null)))
                Just earlier
                    | not (tokenSurvived txt current remap earlier) ->
                        respond (Right (InR (InR J.Null)))
                Just earlier -> do
                    imported <- case parsed of
                        Right expr ->
                            case importJump txt expr earlier of
                                Nothing ->
                                    return Nothing
                                Just (imp, path) ->
                                    openImported docUri imp path
                        Left _ ->
                            return Nothing
                    let declared = do
                            decl <- declAt txt (sites backend txt) earlier
                            guard (not (syntheticDecl decl))
                            J.Location docUri <$> currentRange txt current remap (declSrc decl)
                    case imported <|> declared of
                        Just loc ->
                            respond (Right (InL (J.Definition (InL loc))))
                        Nothing ->
                            respond (Right (InR (InR J.Null)))

-- | The names bound around an expression, innermost first.  A @let@ name has
--   its value, the names around that value, and what the caller wants to know
--   about the binder.  A function's variable has 'Nothing'.
newtype Names a = Names [(Text, Maybe (Expr Src Import, Names a, a))]

bindName :: Text -> Maybe (Expr Src Import, a) -> Names a -> Names a
bindName binder bound outer@(Names names) =
    Names ((binder, fmap inScope bound) : names)
  where
    inScope (value_, about) = (value_, outer, about)

lookupName :: Var -> Names a -> Maybe (Expr Src Import, Names a, a)
lookupName (V wanted index) (Names names) =
    case drop index [ bound | (other, bound) <- names, other == wanted ] of
        bound : _ -> bound
        [] -> Nothing

-- | A field projection whose root is an import, and the labels from that
--   import out to the field under the cursor.
importJump :: Text -> Expr Src Import -> (Int, Int) -> Maybe (Import, [Text])
importJump txt root pos = go (Names []) root
  where
    go ctx (Core.Note _ expr) =
        go ctx expr
    go ctx (Core.Let Binding { Core.variable = boundName, Core.annotation = ann, Core.value = letValue } body) =
        let inAnn = case ann of
                Just (_, typ) -> go ctx typ
                Nothing -> Nothing
        in  inAnn
                <|> go ctx letValue
                <|> go (bindName boundName (Just (letValue, ())) ctx) body
    go ctx (Core.Lam _ FunctionBinding { functionBindingVariable = x, functionBindingAnnotation = domain } body) =
        go ctx domain <|> go (bindName x Nothing ctx) body
    go ctx (Core.Pi _ x domain codomain) =
        go ctx domain <|> go (bindName x Nothing ctx) codomain
    go ctx (Core.Field base (FieldSelection (Just Src { srcEnd = labelStart }) fieldLabel (Just Src { srcStart = labelEnd }))) =
        let labelSrc = makeSrcForLabel labelStart labelEnd fieldLabel
        in if srcContains txt labelSrc pos
            then do
                (imp, path) <- resolve ctx base
                return (imp, path ++ [fieldLabel])
            else go ctx base
    go ctx expr =
        foldr (\child acc -> go ctx child <|> acc) Nothing (toListOf Core.subExpressions expr)

    resolve ctx (Core.Note _ expr) =
        resolve ctx expr
    resolve _ (Core.Embed imp) =
        Just (imp, [])
    resolve ctx (Core.Annot expr _) =
        resolve ctx expr
    resolve ctx (Core.Field expr (FieldSelection _ fieldLabel _)) = do
        (imp, path) <- resolve ctx expr
        return (imp, path ++ [fieldLabel])
    resolve ctx (Core.Var v) = do
        (letValue, outer, ()) <- lookupName v ctx
        resolve outer letValue
    resolve _ _ =
        Nothing

-- | Where a field path is bound inside an imported file.
data ImportedField = Landed Src | Deeper Import [Text]

locateField :: Expr Src Import -> [Text] -> Maybe ImportedField
locateField expr path = go (Names []) expr path
  where
    go ctx (Core.Note _ inner) remaining =
        go ctx inner remaining
    go ctx (Core.Let Binding { Core.bindingSrc0 = before, Core.variable = boundName, Core.bindingSrc1 = after, Core.value = letValue } body) remaining =
        go (bindName boundName (Just (letValue, binderSrc before after boundName)) ctx) body remaining
    go ctx (Core.Lam _ FunctionBinding { functionBindingVariable = x } body) remaining =
        go (bindName x Nothing ctx) body remaining
    go ctx (Core.Pi _ x _ body) remaining =
        go (bindName x Nothing ctx) body remaining
    go ctx (Core.Annot inner _) remaining =
        go ctx inner remaining
    go ctx (Core.Field base (FieldSelection _ fieldLabel _)) remaining =
        go ctx base (fieldLabel : remaining)
    go ctx (Core.RecordLit fields) (fieldLabel : rest) =
        case DMap.lookup fieldLabel fields of
            Just RecordField { recordFieldSrc0 = Just Src { srcEnd = labelStart }, recordFieldValue = fieldValue, recordFieldSrc1 = Just Src { srcStart = labelEnd } } ->
                let keySrc = makeSrcForLabel labelStart labelEnd fieldLabel
                    landed = case follow ctx fieldValue of
                        Just found ->
                            found
                        Nothing ->
                            Landed keySrc
                in if null rest
                    then Just landed
                    else case denote fieldValue of
                        Core.Embed imp ->
                            Just (Deeper imp rest)
                        _ ->
                            go ctx fieldValue rest <|> Just (Landed keySrc)
            _ ->
                Nothing
    go ctx (Core.Var v) remaining =
        case lookupName v ctx of
            Just (letValue, outer, decl)
                | null remaining ->
                    Just (Landed decl)
                | otherwise ->
                    go outer letValue remaining
            Nothing ->
                Nothing
    -- The fetched text is itself an import, such as an environment variable
    -- whose value is `./lib.dhall`.  Follow that import; if its source was
    -- not fetched, the caller opens this text instead.
    go _ (Core.Embed imp) remaining
        | not (null remaining) =
            Just (Deeper imp remaining)
    go _ _ _ =
        Nothing

    follow ctx followed =
        case denote followed of
            Core.Var v -> do
                (_, _, decl) <- lookupName v ctx
                return (Landed decl)
            _ ->
                Nothing

    binderSrc (Just Src { srcEnd = labelStart }) (Just Src { srcStart = labelEnd }) boundName =
        makeSrcForLabel labelStart labelEnd boundName
    binderSrc _ _ boundName =
        Src (Pos.initialPos "<binder>") (Pos.initialPos "<binder>") boundName

    denote (Core.Note _ inner) = denote inner
    denote other = other

openImported :: J.Uri -> Import -> [Text] -> HandlerM (Maybe J.Location)
openImported docUri imp path = do
    importer <- fileIdentifierFromUri docUri
    openFrom importer imp path

-- | The text that ranges into an import refer to, and the location of a span
--   of that text.
data ImportSource = ImportSource Text (Src -> HandlerM J.Location)

-- | Go to the field at @path@ inside the import @imp@, written in @importer@.
openFrom :: FileIdentifier -> Import -> [Text] -> HandlerM (Maybe J.Location)
openFrom importer imp path = openFromSeen Set.empty importer imp path

openFromSeen
    :: Set.Set (Import.Chained, [Text])
    -> FileIdentifier
    -> Import
    -> [Text]
    -> HandlerM (Maybe J.Location)
openFromSeen _ _ (Import _ mode) _ | mode /= Code =
    return Nothing
openFromSeen seen importer imp@(Import (ImportHashed _ importType_) _) path = do
    cache <- readImportCache
    let chained = childImport importer cache imp
        -- `env:` and `missing` have no directory, so a view of them is
        -- analysed as part of the file that imported them.
        inner = case importType_ of
            Env _ -> importer
            Missing -> importer
            _ -> fileIdentifierFromChained chained
        key = (chained, path)
    if Set.member key seen
        then return Nothing
        else do
            found <- importSource inner chained imp
            case found of
                Nothing ->
                    return Nothing
                Just (ImportSource contents_ locate) -> do
                    parsedBody <- parseDoc contents_
                    case parsedBody of
                        Left _ ->
                            return Nothing
                        Right expr ->
                            case locateField expr path of
                                Just (Landed src) ->
                                    Just <$> locate src
                                Just (Deeper nested rest) -> do
                                    nestedLocation <-
                                        if followable nested
                                            then openFromSeen (Set.insert key seen) inner nested rest
                                            else return Nothing
                                    case nestedLocation of
                                        Just nested_ ->
                                            return (Just nested_)
                                        Nothing ->
                                            Just <$> locate (startSrc expr)
                                Nothing ->
                                    return Nothing
  where
    -- A relative path in an `env:` value is loaded from the server's working
    -- directory, so there is no file next to the importer to go to.
    followable (Import (ImportHashed _ (Local prefix _)) _)
        | Env _ <- importType_ = prefix /= Here && prefix /= Parent
    followable _ = True

-- | A local import is the file itself, as the editor has it.  Anything else is
--   a read-only 'dhall-import:' view: of the fetched text, or else of the
--   semantic-cache entry.
importSource
    :: FileIdentifier
    -- ^ What relative imports inside the text are relative to
    -> Import.Chained
    -> Import
    -> HandlerM (Maybe ImportSource)
importSource inner chained (Import (ImportHashed hash _) _) = do
    sourcesRef <- use importSources
    sources <- liftIO (readIORef sourcesRef)
    let fetched = Map.lookup chained sources >>= Import.resolvedSourceText
    local <- case (hash, localImportPath chained) of
        -- A hashed import is the product that was loaded, not whatever the
        -- live file contains now.
        (Just _, _) ->
            return Nothing
        (_, Nothing) ->
            return Nothing
        (_, Just getPath) -> do
            path <- liftIO (normalise <$> getPath)
            let uri_ = filePathToUri path
            inEditor <- tryReadUri uri_
            onDisk <- case inEditor of
                Just contents_ ->
                    return (Just contents_)
                Nothing -> do
                    exists <- liftIO (doesFileExist path)
                    if exists
                        then Just <$> liftIO (Text.IO.readFile path)
                        else return Nothing
            let openFile contents_ =
                    ImportSource contents_ (return . locationOf uri_ contents_)
            return (fmap openFile onDisk)
    case (fetched, local) of
        (Just contents_, _) | isJust hash ->
            return (Just (mirrored "" contents_))
        (_, Just found) ->
            return (Just found)
        (Just contents_, _) ->
            return (Just (mirrored "" contents_))
        (Nothing, Nothing) -> do
            decoded <- liftIO (maybe (return Nothing) Import.decodeSemanticCache hash)
            cfg@ServerConfig { maxOutputSize } <- liftLSP LSP.getConfig
            let cseOpts = cseOptionsFromServerConfig cfg
            return
                ( fmap
                    (mirrored " (decoded)" . renderDecoded maxOutputSize cseOpts)
                    decoded
                )
  where
    -- Ranges into this text only make sense in this text, so it gets a name
    -- of its own even when there is also a local file.
    mirrored suffix contents_ =
        ImportSource contents_ (publishImport inner title_ contents_)
      where
        title_ =
            Core.pretty (Import.chainedImport (identifierChained inner))
                <> " "
                <> Core.pretty (Import.chainedImport chained)
                <> suffix

startSrc :: Expr Src Import -> Src
startSrc (Core.Note src _) =
    src
startSrc _ =
    Src (Pos.initialPos "<import>") (Pos.initialPos "<import>") ""

-- | Write a 'dhall-import:' view and return a location in it.  The cache file
--   stays, because the editor reads it through 'dhall/importSource'.
publishImport :: FileIdentifier -> Text -> Text -> Src -> HandlerM J.Location
publishImport origin title_ bodyText src = do
    dir <- liftIO (getXdgDirectory XdgCache ("dhall-lsp" </> "sources"))
    liftIO (createDirectoryIfMissing True dir)
    let mirrorName = fileName title_
        mirrorPath = dir </> mirrorName
    liftIO (Text.IO.writeFile mirrorPath bodyText)
    originsRef <- use mirrorOrigins
    liftIO $
        modifyIORef' originsRef $
              Map.insert mirrorName (identifierChained origin)
            . Map.insert mirrorPath (identifierChained origin)
    return (locationOf (J.Uri ("dhall-import:///" <> Text.pack mirrorName)) bodyText src)

referencesHandler :: Handlers HandlerM
referencesHandler =
    LSP.requestHandler SMethod_TextDocumentReferences \request respond ->
        handleErrorWithDefault respond (InR J.Null) do
            let docUri = request ^. params . textDocument . uri
            current <- readUri docUri
            (txt, remap) <- sourceForNav docUri current
            let pos = posOf current (request ^. params . position)
            backend <- askParserImplementation
            let found = sites backend txt
            case declAt txt found =<< toEarlier remap pos of
                Nothing ->
                    respond (Right (InR J.Null))
                Just decl ->
                    let locations =
                            [ J.Location docUri range_
                            | ScopeFragment src scopeKind <- found
                            , sameDecl decl (ScopeFragment src scopeKind)
                            , Just range_ <- [currentRange txt current remap src]
                            ]
                    in respond (Right (InL locations))

highlightHandler :: Handlers HandlerM
highlightHandler =
    LSP.requestHandler SMethod_TextDocumentDocumentHighlight \request respond ->
        handleErrorWithDefault respond (InR J.Null) do
            let docUri = request ^. params . textDocument . uri
            current <- readUri docUri
            (txt, remap) <- sourceForNav docUri current
            let pos = posOf current (request ^. params . position)
            backend <- askParserImplementation
            let found = sites backend txt
            case declAt txt found =<< toEarlier remap pos of
                Nothing ->
                    respond (Right (InR J.Null))
                Just decl ->
                    let highlights =
                            [ J.DocumentHighlight
                                { _range = range_
                                , _kind = Just J.DocumentHighlightKind_Read
                                }
                            | ScopeFragment src scopeKind <- found
                            , sameDecl decl (ScopeFragment src scopeKind)
                            , Just range_ <- [currentRange txt current remap src]
                            ]
                    in respond (Right (InL highlights))

renameHandler :: Handlers HandlerM
renameHandler =
    LSP.requestHandler SMethod_TextDocumentRename \request respond ->
        handleErrorWithDefault respond (InR J.Null) do
            let docUri = request ^. params . textDocument . uri
                replacement = request ^. params . newName
            txt <- readUri docUri
            let pos = posOf txt (request ^. params . position)
            backend <- askParserImplementation
            let found = sites backend txt
            case declAt txt found pos of
                Nothing ->
                    respond (Right (InR J.Null))
                Just decl ->
                    case renameEdits backend txt decl replacement of
                        Left refusal ->
                            throwE (Warning, refusal)
                        Right changed -> do
                            let textEdits_ =
                                    [ J.TextEdit
                                        { _range = rangeToJSON (characterRangeToUtf16 txt range_)
                                        , _newText = new
                                        }
                                    | (range_, new) <- changed
                                    ]
                                _changes = Just (Map.singleton docUri textEdits_)
                                _documentChanges = Nothing
                                _changeAnnotations = Nothing
                            respond (Right (InL J.WorkspaceEdit {..}))

symbolsHandler :: Handlers HandlerM
symbolsHandler =
    LSP.requestHandler SMethod_TextDocumentDocumentSymbol \request respond ->
        handleErrorWithDefault respond (InR (InR J.Null)) do
            let docUri = request ^. params . textDocument . uri
            current <- readUri docUri
            (txt, remap) <- sourceForNav docUri current
            backend <- askParserImplementation
            let infos =
                    [ J.SymbolInformation
                        { _name = boundName
                        , _kind = J.SymbolKind_Variable
                        , _tags = Nothing
                        , _deprecated = Nothing
                        , _location = J.Location docUri range_
                        , _containerName = Nothing
                        }
                    | ScopeFragment _ (NameDeclaration (NameDecl src boundName _)) <- sites backend txt
                    , Just range_ <- [currentRange txt current remap src]
                    ]
            respond (Right (InL infos))

foldingHandler :: Handlers HandlerM
foldingHandler =
    LSP.requestHandler SMethod_TextDocumentFoldingRange \request respond ->
        handleErrorWithDefault respond (InR J.Null) do
            let docUri = request ^. params . textDocument . uri
            current <- readUri docUri
            (txt, remap) <- sourceForNav docUri current
            parsed <- parseDoc txt
            case parsed of
                Left _ ->
                    respond (Right (InR J.Null))
                Right expr ->
                    respond (Right (InL (mapMaybe (currentFold current remap) (foldRanges txt expr))))

-- | Move a folding range of the navigation text into the buffer.
currentFold :: Text -> Remap -> J.FoldingRange -> Maybe J.FoldingRange
currentFold current Remap{ toCurrent } fold_ = do
    let point lineNumber column =
            (fromIntegral lineNumber, maybe 0 fromIntegral column)
    Range (firstLine, firstColumn) (lastLine, lastColumn) <-
        toCurrent
            (Range
                (point (fold_ ^. startLine) (fold_ ^. startCharacter))
                (point (fold_ ^. endLine) (fold_ ^. endCharacter)))
    let Range (utf16StartLine, utf16StartCol) (utf16EndLine, utf16EndCol) =
            characterRangeToUtf16 current (Range (firstLine, firstColumn) (lastLine, lastColumn))
    return fold_
        { J._startLine = fromIntegral utf16StartLine
        , J._startCharacter = Just (fromIntegral utf16StartCol)
        , J._endLine = fromIntegral utf16EndLine
        , J._endCharacter = Just (fromIntegral utf16EndCol)
        }

foldRanges :: Text -> Expr Src a -> [J.FoldingRange]
foldRanges txt expr = dedupe (go expr')
  where
    expr' = fromMaybe expr (splitMultiLetSrc expr)

    go (Core.Note src (Core.Let bind@Binding { annotation = ann, value = bound } rest)) =
        maybeToList (letValueFold src bind)
            ++ maybe [] (go . snd) ann
            ++ go bound
            ++ go rest
    go (Core.Let bind@Binding { annotation = ann, value = bound } rest) =
        maybeToList (letValueFoldFromBinding bind)
            ++ maybe [] (go . snd) ann
            ++ go bound
            ++ go rest
    go (Core.Note src e) =
        [rangeOf src | spansLines src, foldable (Core.shallowDenote e), not (tighter e)]
            ++ childNodes e
    go e =
        childNodes e

    childNodes (Core.Note src e) =
        go (Core.Note src e)
    childNodes e =
        concatMap childNodes (toListOf Core.subExpressions e)

    -- A let value is often wrapped in a second note that runs up to the next
    -- binding.  Fold the inner note, which is the expression itself.
    tighter inner =
        case inner of
            Core.Note src' _ ->
                spansLines src' && foldable (Core.shallowDenote inner)
            _ ->
                False

    spansLines src =
        let Range (firstLine, _) (lastLine, _) = tightRangeFromDhall txt src
        in firstLine /= lastLine

    srcToRangeExact = rangeToJSON . tightRangeFromDhall txt

    -- Fold `let a = <value>` without swallowing the next `let` or the `in`.
    letValueFold letSrc Binding { annotation = ann, value = bound } =
        foldFromTo (srcToRangeExact letSrc) (mapMaybe noteSrc (maybeToList (fmap snd ann) ++ [bound]))

    -- A later binding in a multi-let chain may have no `Note` around the
    -- `let` itself.  Recover the keyword from the whitespace after `let`.
    letValueFoldFromBinding Binding { bindingSrc0, annotation = ann, value = bound } = do
        Src { srcStart = keywordEnd } <- bindingSrc0
        let keywordRange = srcToRangeExact (Src keywordEnd keywordEnd "")
            J.Range (J.Position line_ col) _ = keywordRange
            letStart = J.Range (J.Position line_ (max 0 (col - 3))) (J.Position line_ col)
        foldFromTo letStart (mapMaybe noteSrc (maybeToList (fmap snd ann) ++ [bound]))

    foldFromTo (J.Range (J.Position firstLine firstCol) _) srcs =
        case srcs of
            [] ->
                Nothing
            _ ->
                let J.Range _ (J.Position lastLine lastCol) =
                        maximumBy (comparing endPos) (map srcToRangeExact srcs)
                in if firstLine == lastLine
                    then Nothing
                    else Just J.FoldingRange
                        { _startLine = firstLine
                        , _startCharacter = Just firstCol
                        , _endLine = lastLine
                        , _endCharacter = Just lastCol
                        , _kind = Just J.FoldingRangeKind_Region
                        , _collapsedText = Just "..."
                        }

    endPos (J.Range _ pos) = pos

    noteSrc (Core.Note src _) = Just src
    noteSrc _ = Nothing

    foldable (Core.Lam _ _ _) = True
    foldable (Core.Pi _ _ _ _) = True
    foldable (Core.Record _) = True
    foldable (Core.RecordLit _) = True
    foldable (Core.Union _) = True
    foldable (Core.BoolIf _ _ _) = True
    foldable (Core.Merge _ _ _) = True
    foldable (Core.TextLit _) = True
    foldable (Core.ListLit _ xs) = not (null (toList xs))
    foldable _ = False

    rangeOf src =
        let J.Range (J.Position firstLine firstCol) (J.Position lastLine lastCol) = srcToRangeExact src
        in J.FoldingRange
            { _startLine = firstLine
            , _startCharacter = Just firstCol
            , _endLine = lastLine
            , _endCharacter = Just lastCol
            , _kind = Just J.FoldingRangeKind_Region
            , _collapsedText = Nothing
            }

    dedupe = snd . foldl' keep (Set.empty, [])
    keep (seen, acc) foldRange
        | Set.member (foldRange ^. startLine) seen =
            (seen, acc)
        | otherwise =
            (Set.insert (foldRange ^. startLine) seen, acc ++ [foldRange])

semanticTokensHandler :: Handlers HandlerM
semanticTokensHandler =
    LSP.requestHandler SMethod_TextDocumentSemanticTokensFull \request respond ->
        handleErrorWithDefault respond (InR J.Null) do
            let docUri = request ^. params . textDocument . uri
            current <- readUri docUri
            (txt, remap) <- sourceForNav docUri current
            backend <- askParserImplementation
            let encoded =
                    encodeNameTokens
                        [ range_
                        | ScopeFragment src _ <- sites backend txt
                        , Just range_ <- [currentRange txt current remap src]
                        ]
                tokens = J.SemanticTokens { _resultId = Nothing, _data_ = encoded }
            respond (Right (InL tokens))

encodeNameTokens :: [J.Range] -> [J.UInt]
encodeNameTokens = snd . foldl step ((0, 0), [])
  where
    step ((prevLine, prevCol), acc) tokenRange =
        let J.Range (J.Position tokenLine tokenCol) (J.Position _ endCol) = tokenRange
            lineDelta = tokenLine - prevLine
            deltaCol = if lineDelta == 0 then tokenCol - prevCol else tokenCol
            len = if endCol >= tokenCol then endCol - tokenCol else 1
            piece =
                [ fromIntegral lineDelta
                , fromIntegral deltaCol
                , fromIntegral len
                , 0
                , 0
                ]
        in ((tokenLine, tokenCol), acc ++ piece)

-- | Hoist every bare-import @let@ (including nested scopes) to a top-level
--   multi-let, sorted by name, and drop unused import lets.
--
--   A bare import is @let x = ./path@ or @let x = https://…@, not
--   @let x = 1 + ./path@.  'Nothing' means there is no such binding.  'Left'
--   is a refusal the editor can show.
organizeImports :: ParserImplementation -> Text -> Maybe (Either Text Text)
organizeImports backend txt = do
    expr <- either (const Nothing) Just (parse backend txt)
    let importSites = importLetSites txt expr
        expected =
            length
                [ binding
                | (bindings, _) <- letChains expr
                , binding <- bindings
                , importExpr (Core.value binding)
                ]
    guard (not (null importSites))
    let used = [ site | site <- importSites, importUsed site ]
        unused = [ site | site <- importSites, not (importUsed site) ]
        usedNames = map importName used
    if length importSites /= expected
        then return (Left "Could not locate an import binding in the source.")
        else if length usedNames /= length (Set.fromList usedNames)
            then return (Left "An import name is bound twice.")
            else if importWouldBeCaptured txt expr used
                then return (Left "Hoisting this import would be captured by another binder of the same name.")
                else if alreadyOrganized txt expr used unused
                    then return (Left "Imports are already organized.")
                    else do
                        let remaining =
                                applyTextEdits txt (map (\r -> (r, "")) (importDeleteRanges txt expr))
                            hoisted =
                                Text.unlines
                                    (map importText (sortOn importName used))
                            (trivia, rest) = splitLeadingTrivia remaining
                            header = finalizeHeader (dropBannerLines trivia)
                            rebuilt =
                                if null used
                                    then header <> rest
                                    else header <> importsComment <> "\n" <> hoisted <> "in\n" <> rest
                        if rebuilt == txt
                            then return (Left "Imports are already organized.")
                            else return (Right rebuilt)

data ImportLet = ImportLet
    { importName :: Text
    , importUsed :: Bool
    , importText :: Text
    , importBinding :: Binding Src Import
    }

importLetSites :: Text -> Expr Src Import -> [ImportLet]
importLetSites txt expr =
    [ ImportLet
        { importName = Core.variable binding
        , importUsed = freeIn (V (Core.variable binding) 0) rest
        , importText = Text.strip (Linting.slice txt startPos endPos)
        , importBinding = binding
        }
    | (bindings, body) <- letChains expr
    , (index, binding) <- zip [0 ..] bindings
    , importExpr (Core.value binding)
    , Just startPos <- [letKeyword txt binding]
    , Just endPos <- [exprEnd txt (Core.value binding)]
    , let rest = wrapInLets (drop (index + 1) bindings) body
    ]

importDeleteRanges :: Text -> Expr Src Import -> [Range]
importDeleteRanges txt expr =
    concatMap chainDeletes (letChains expr)
  where
    chainDeletes (bindings, body)
        | not (null bindings) && all (importExpr . Core.value) bindings =
            maybeToList $ do
                startPos <- letKeyword txt (head bindings)
                endPos <- exprStart txt body
                return (Range startPos endPos)
        | otherwise =
            [ deleteRange
            | (index, binding) <- zip [0 ..] bindings
            , importExpr (Core.value binding)
            , Just deleteRange <- [deleteLetRange txt bindings body index]
            ]

importsComment :: Text
importsComment = "-- Imports."

-- | Dhall whitespace, comments, and shebangs before the first real token.
splitLeadingTrivia :: Text -> (Text, Text)
splitLeadingTrivia txt =
    let (shebangs, afterShebang) = takeShebangs txt
        (whitespace, rest) = takeWhitespace afterShebang
    in (shebangs <> whitespace, rest)

takeShebangs :: Text -> (Text, Text)
takeShebangs txt
    | "#!" `Text.isPrefixOf` txt =
        let (shebangLine, after) = takeLine txt
            (more, rest) = takeShebangs after
        in (shebangLine <> more, rest)
    | otherwise =
        ("", txt)

takeWhitespace :: Text -> (Text, Text)
takeWhitespace txt
    | Text.null txt =
        ("", txt)
    | Just (c, _) <- Text.uncons txt
    , c == ' ' || c == '\t' || c == '\n' =
        let (run, after) = Text.span isHorizontalOrNewline txt
            (more, rest) = takeWhitespace after
        in (run <> more, rest)
    | "\r\n" `Text.isPrefixOf` txt =
        let (more, rest) = takeWhitespace (Text.drop 2 txt)
        in ("\r\n" <> more, rest)
    | "--" `Text.isPrefixOf` txt =
        let (comment, after) = takeLine txt
            (more, rest) = takeWhitespace after
        in (comment <> more, rest)
    | "{-" `Text.isPrefixOf` txt =
        case takeBlockComment txt of
            Nothing ->
                ("", txt)
            Just (comment, after) ->
                let (more, rest) = takeWhitespace after
                in (comment <> more, rest)
    | otherwise =
        ("", txt)

takeLine :: Text -> (Text, Text)
takeLine txt =
    let (prefix, after) = Text.break (\c -> c == '\n' || c == '\r') txt
    in case Text.uncons after of
        Just ('\n', rest) ->
            (prefix <> "\n", rest)
        Just ('\r', rest)
            | "\n" `Text.isPrefixOf` rest ->
                (prefix <> "\r\n", Text.drop 1 rest)
            | otherwise ->
                (prefix <> "\r", rest)
        _ ->
            (prefix, after)

takeBlockComment :: Text -> Maybe (Text, Text)
takeBlockComment txt
    | "{-" `Text.isPrefixOf` txt =
        go (1 :: Int) (Text.drop 2 txt) "{-"
    | otherwise =
        Nothing
  where
    go n rest acc
        | n == 0 =
            Just (acc, rest)
        | Text.null rest =
            Nothing
        | "{-" `Text.isPrefixOf` rest =
            go (n + 1) (Text.drop 2 rest) (acc <> "{-")
        | "-}" `Text.isPrefixOf` rest =
            go (n - 1) (Text.drop 2 rest) (acc <> "-}")
        | otherwise =
            case Text.uncons rest of
                Nothing ->
                    Nothing
                Just (c, rest') ->
                    go n rest' (acc <> Text.singleton c)

isHorizontalOrNewline :: Char -> Bool
isHorizontalOrNewline c = c == ' ' || c == '\t' || c == '\n'

isDhallSpace :: Char -> Bool
isDhallSpace c = c == ' ' || c == '\t' || c == '\n' || c == '\r'

isImportsBannerLine :: Text -> Bool
isImportsBannerLine comment = Text.strip comment == importsComment

dropBannerLines :: Text -> Text
dropBannerLines =
    Text.unlines . filter (not . isImportsBannerLine) . Text.lines

finalizeHeader :: Text -> Text
finalizeHeader trivia =
    let trimmed = Text.dropWhileEnd isDhallSpace trivia
    in if Text.null trimmed then "" else trimmed <> "\n"

hasImportsComment :: Text -> Bool
hasImportsComment txt =
    any isImportsBannerLine (Text.lines trivia)
  where
    (trivia, _) = splitLeadingTrivia txt

alreadyOrganized :: Text -> Expr Src Import -> [ImportLet] -> [ImportLet] -> Bool
alreadyOrganized txt expr used unused =
    null unused
        && map Core.variable lead == map importName (sortOn importName used)
        && not (hasBareImportLet rest)
        && (null used || hasImportsComment txt)
  where
    (lead, rest) = leadingImportLets expr

leadingImportLets :: Expr Src Import -> ([Binding Src Import], Expr Src Import)
leadingImportLets expr =
    case stripNotes expr of
        Core.Let binding body ->
            let Core.MultiLet bindings rest = Core.multiLet binding body
                (lead, trailing) = span (importExpr . Core.value) (toList bindings)
            in (lead, wrapInLets trailing rest)
        _ ->
            ([], expr)
  where
    stripNotes (Core.Note _ inner) = stripNotes inner
    stripNotes inner = inner

hasBareImportLet :: Expr Src Import -> Bool
hasBareImportLet expr =
    or
        [ importExpr (Core.value binding)
        | Core.Let binding _ <- universeOf Core.subExpressions expr
        ]

importWouldBeCaptured :: Text -> Expr Src Import -> [ImportLet] -> Bool
importWouldBeCaptured txt expr used =
    any captured used
  where
    fragments = scopeFragments expr
    remaining = remainingBinders expr
    captured site =
        case letName (importBinding site) of
            Nothing ->
                False
            Just nameSrc ->
                let uses =
                        [ src
                        | ScopeFragment src (NameUse (NameDecl boundSrc usedName _)) <- fragments
                        , boundSrc == nameSrc
                        , usedName == importName site
                        ]
                    sameName (boundName, _) = boundName == importName site
                in any (\binderSrc -> any (rangeContains txt binderSrc) uses)
                    (map snd (filter sameName remaining))

-- Binders that remain after import lets are removed, with a source span that
-- covers their scope.  A remaining binder of the same name that encloses a
-- use of a hoisted import would capture it.
remainingBinders :: Expr Src Import -> [(Text, Src)]
remainingBinders = go
  where
    go (Core.Note src (Core.Lam _ FunctionBinding { functionBindingVariable = n, functionBindingAnnotation = ann } body)) =
        (n, src) : go ann ++ go body
    go (Core.Note src (Core.Pi _ n ann body)) =
        (n, src) : go ann ++ go body
    go (Core.Note src (Core.Let binding rest)) =
        let inner =
                maybe [] (go . snd) (Core.annotation binding)
                    ++ go (Core.value binding)
                    ++ go rest
        in if importExpr (Core.value binding)
            then inner
            else (Core.variable binding, src) : inner
    go (Core.Let binding rest) =
        maybe [] (go . snd) (Core.annotation binding)
            ++ go (Core.value binding)
            ++ go rest
    go (Core.Note _ inner) =
        go inner
    go inner =
        concatMap go (toListOf Core.subExpressions inner)

importExpr :: Expr Src Import -> Bool
importExpr (Core.Note _ expr) = importExpr expr
importExpr (Core.Embed _) = True
importExpr _ = False

-- | Inline the @let@ binder under the selection.
--
--   'Nothing' means the selection is not a @let@ binder.  'Left' is a refusal.
inlineLet :: ParserImplementation -> Text -> J.Range -> Maybe (Either Text Text)
inlineLet backend txt selected = do
    expr <- either (const Nothing) Just (parse backend txt)
    (letSrc, binding, body) <- findLetBinder txt (characterRange txt selected) expr
    let name_ = Core.variable binding
        letValue = Core.value binding
    binderSrc <- letName binding
    if containsAssert letValue
        then return (Left "The binding contains an assert.")
        else do
            let fragments = scopeFragments expr
                uses =
                    [ src
                    | ScopeFragment src (NameUse (NameDecl boundSrc usedName _)) <- fragments
                    , boundSrc == binderSrc
                    , usedName == name_
                    ]
                indexed =
                    any (indexedUse txt name_ body) fragments
            if indexed
                then return (Left "The body uses a variable of the form name@n.")
                else if any (captures txt letValue body) uses
                    then return (Left "Inlining would capture a variable.")
                    else do
                        bodySrc <- case body of
                            Core.Note src _ -> Just src
                            _ -> Nothing
                        let Range prefixStart _ = exactRangeFromDhall txt letSrc
                            Range prefixEnd _ = exactRangeFromDhall txt bodySrc
                            valueText = Text.strip $ case letValue of
                                Core.Note (Src _ _ slice) _ -> slice
                                _ -> Core.pretty letValue
                            wrapped = parenthesize valueText
                            replacements =
                                (Range prefixStart prefixEnd, "")
                                    : [ (exactRangeFromDhall txt src, wrapped) | src <- uses ]
                        return (Right (applyTextEdits txt replacements))

-- | The binder name, between the whitespace after @let@ and the whitespace
--   before @:@ or @=@.
letName :: Binding Src Import -> Maybe Src
letName
    Binding
        { bindingSrc0 = Just Src { srcEnd = nameStart }
        , bindingSrc1 = Just Src { srcStart = nameEnd }
        , variable = name_
        } =
        Just (makeSrcForLabel nameStart nameEnd name_)
letName _ =
    Nothing

-- | Find the let binder whose name span meets the selection.  Any overlap
--   counts, so a cursor on either edge of the name or a selection touching
--   the name qualifies.
findLetBinder
    :: Text
    -> Range
    -> Expr Src Import
    -> Maybe (Src, Binding Src Import, Expr Src Import)
findLetBinder txt selected (Core.Note src (Core.Let binding body))
    | Just nameSrc <- letName binding
    , rangesMeetRange selected (exactRangeFromDhall txt nameSrc) =
        Just (src, binding, body)
    | otherwise =
        findLetBinder txt selected (Core.value binding) <|> findLetBinder txt selected body
findLetBinder txt selected (Core.Note _ expr) =
    findLetBinder txt selected expr
findLetBinder txt selected (Core.Let binding body)
    | Just nameSrc <- letName binding
    , rangesMeetRange selected (exactRangeFromDhall txt nameSrc) =
        Just (fromMaybe nameSrc (Core.bindingSrc0 binding), binding, body)
    | otherwise =
        findLetBinder txt selected (Core.value binding) <|> findLetBinder txt selected body
findLetBinder txt selected expr =
    listToMaybe
        (mapMaybe (findLetBinder txt selected) (toListOf Core.subExpressions expr))

containsAssert :: Expr s a -> Bool
containsAssert (Core.Assert _) = True
containsAssert (Core.Note _ expr) = containsAssert expr
containsAssert expr = any containsAssert (toListOf Core.subExpressions expr)

indexedUse :: Text -> Text -> Expr Src Import -> ScopeFragment Import -> Bool
indexedUse txt name_ body (ScopeFragment src _) =
    case body of
        Core.Note bodySrc _ ->
            rangeContains txt bodySrc src
                && case Text.stripPrefix (name_ <> "@") (srcSlice src) of
                    Just rest ->
                        case reads (Text.unpack rest) of
                            [(n, "")] -> n > (0 :: Int)
                            _ -> False
                    Nothing ->
                        False
        _ ->
            False

captures :: Text -> Expr Src Import -> Expr Src Import -> Src -> Bool
captures txt letValue body useSrc =
    let Range left _ = exactRangeFromDhall txt useSrc
    in not (Set.null (Set.intersection (freeNames letValue) (enclosed txt left body)))

freeNames :: Expr s a -> Set.Set Text
freeNames = go Map.empty
  where
    go counts (Core.Note _ expr) =
        go counts expr
    go counts (Core.Var (V name_ index))
        | index >= Map.findWithDefault 0 name_ counts =
            Set.singleton name_
        | otherwise =
            Set.empty
    go counts (Core.Lam _ FunctionBinding { functionBindingVariable = x, functionBindingAnnotation = ann } body) =
        go counts ann <> go (Map.insertWith (+) x 1 counts) body
    go counts (Core.Pi _ x ann body) =
        go counts ann <> go (Map.insertWith (+) x 1 counts) body
    go counts (Core.Let Binding { variable = x, annotation = ann, value = bound } body) =
        goAnn counts ann <> go counts bound <> go (Map.insertWith (+) x 1 counts) body
    go counts expr =
        foldMap (go counts) (toListOf Core.subExpressions expr)

    goAnn _ Nothing = Set.empty
    goAnn counts (Just (_, expr)) = go counts expr

enclosed :: Text -> (Int, Int) -> Expr Src a -> Set.Set Text
enclosed txt pos (Core.Note _ (Core.Lam _ FunctionBinding { functionBindingVariable = x, functionBindingAnnotation = ann } body))
    | exprContains txt pos body =
        Set.insert x (enclosed txt pos body) <> enclosed txt pos ann
    | otherwise =
        enclosed txt pos ann
enclosed txt pos (Core.Note _ (Core.Pi _ x ann body))
    | exprContains txt pos body =
        Set.insert x (enclosed txt pos body)
    | otherwise =
        enclosed txt pos ann
enclosed txt pos (Core.Note _ (Core.Let Binding { variable = x, annotation = ann, value = bound } body))
    | exprContains txt pos body =
        Set.insert x (enclosed txt pos body)
    | otherwise =
        enclosedAnn txt pos ann <> enclosed txt pos bound
enclosed txt pos (Core.Note _ expr) =
    enclosed txt pos expr
enclosed txt pos expr =
    foldMap (enclosed txt pos) (toListOf Core.subExpressions expr)

enclosedAnn :: Text -> (Int, Int) -> Maybe (Maybe Src, Expr Src a) -> Set.Set Text
enclosedAnn _ _ Nothing = Set.empty
enclosedAnn txt pos (Just (_, expr)) = enclosed txt pos expr

exprContains :: Text -> (Int, Int) -> Expr Src a -> Bool
exprContains txt pos (Core.Note src _) = srcContains txt src pos
exprContains _ _ _ = False

rangeContains :: Text -> Src -> Src -> Bool
rangeContains txt outer inner =
    let Range left right = exactRangeFromDhall txt outer
        Range innerLeft innerRight = exactRangeFromDhall txt inner
    in left <= innerLeft && innerRight <= right

srcSlice :: Src -> Text
srcSlice (Src _ _ slice) = slice

parenthesize :: Text -> Text
parenthesize valueText
    | Text.null valueText = valueText
    | Text.head valueText `elem` ['(', '{', '[', '<', '"'] = valueText
    | Text.any (\c -> c == ' ' || c == '\n') valueText = "(" <> valueText <> ")"
    | otherwise = valueText

applyTextEdits :: Text -> [(Range, Text)] -> Text
applyTextEdits txt replacements =
    foldl' apply txt (sortOn (Down . startOffset) located)
  where
    located =
        [ (fromOff, toOff, new)
        | (range_, new) <- replacements
        , let Range left right = range_
        , let fromOff = positionToOffset txt left
        , let toOff = positionToOffset txt right
        ]
    startOffset (fromOff, _, _) = fromOff
    apply acc (fromOff, toOff, new) =
        Text.take fromOff acc <> new <> Text.drop toOff acc

codeActionHandler :: EvaluateSettings -> Handlers HandlerM
codeActionHandler _evalSettings =
    LSP.requestHandler SMethod_TextDocumentCodeAction \request respond ->
        handleErrorWithDefault respond (InR J.Null) do
            let docUri = request ^. params . textDocument . uri
                selected = request ^. params . range
                onlyKinds = request ^. params . context . only
            txt <- readUri docUri
            backend <- askParserImplementation
            cfg@ServerConfig { maxOutputSize } <- liftLSP LSP.getConfig
            let cseOpts = cseOptionsFromServerConfig cfg
            errorsRef <- use errors
            errorMap <- liftIO (readIORef errorsRef)
            -- Explain is offered for the client-reported diagnostic under the
            -- cursor (which covers an empty selection on a squiggle), or when
            -- the selection meets a known error range.
            let contextExplainable =
                    [ diag
                    | diag@J.Diagnostic { _source = Just source_ } <-
                        request ^. params . context . diagnostics
                    , source_ == "Dhall.TypeCheck" || source_ == "Dhall.Parser"
                    ]
                explained =
                    [ diagnosis_
                    | Just docErrors <- [Map.lookup docUri errorMap]
                    , err <- errParse docErrors ++ errTypes docErrors
                    , Just diagnosis_ <- [explain cseOpts maxOutputSize err]
                    ]
                explainTarget =
                    case contextExplainable of
                        (diag : _) ->
                            Just (diag ^. range)
                        [] ->
                            case [ rangeToJSON (characterRangeToUtf16 txt (parserRangeToCharacter txt range_))
                                 | Diagnosis _ (Just range_) _ <- explained
                                 , rangesMeet txt selected (parserRangeToCharacter txt range_)
                                 ] of
                                (jrange : _) -> Just jrange
                                [] -> Nothing
                explainOffered = isJust explainTarget || not (null explained)
            let normalize = J.CodeAction
                    { _title = "Normalize selection"
                    , _kind = Just J.CodeActionKind_RefactorRewrite
                    , _diagnostics = Nothing
                    , _isPreferred = Nothing
                    , _disabled = Nothing
                    , _edit = Nothing
                    , _command = Just J.Command
                        { _title = "Normalize selection"
                        , _command = "dhall.server.normalize"
                        , _arguments = Just
                            [ Aeson.toJSON docUri
                            , Aeson.toJSON selected
                            , Aeson.toJSON maxOutputSize
                            ]
                        }
                    , _data_ = Nothing
                    }
            let selectedText = textInRange txt selected
                selectionParses = case parse backend selectedText of
                    Right _ -> True
                    Left _ -> False
                explainAction = J.CodeAction
                    { _title = "Explain error"
                    , _kind = Just J.CodeActionKind_QuickFix
                    , _diagnostics =
                        if null contextExplainable
                            then Nothing
                            else Just contextExplainable
                    , _isPreferred = Nothing
                    , _disabled = Nothing
                    , _edit = Nothing
                    , _command = Just J.Command
                        { _title = "Explain error"
                        , _command = "dhall.server.explain"
                        , _arguments = Just
                            (Aeson.toJSON docUri
                                : [ Aeson.toJSON jrange | Just jrange <- [explainTarget] ])
                        }
                    , _data_ = Nothing
                    }
                extracted = "let extracted = " <> selectedText <> " in extracted"
                _range = selected
                _newText = extracted
                extract = J.CodeAction
                    { _title = "Extract let"
                    , _kind = Just J.CodeActionKind_RefactorExtract
                    , _diagnostics = Nothing
                    , _isPreferred = Nothing
                    , _disabled = Nothing
                    , _edit = Just J.WorkspaceEdit
                        { _changes = Just (Map.singleton docUri [J.TextEdit { _range, _newText }])
                        , _documentChanges = Nothing
                        , _changeAnnotations = Nothing
                        }
                    , _command = Nothing
                    , _data_ = Nothing
                    }
            let removeOffered = listToMaybe
                    [ deleteRange
                    | Right expr <- [parse backend txt]
                    , (matchRange, deleteRange) <- unusedBindingEdits txt expr
                    , rangesMeet txt selected matchRange
                    ]
                removeAction deleteRange = J.CodeAction
                    { _title = "Remove unused let"
                    , _kind = Just J.CodeActionKind_QuickFix
                    , _diagnostics = Nothing
                    , _isPreferred = Just True
                    , _disabled = Nothing
                    , _edit = Just J.WorkspaceEdit
                        { _changes = Just
                            (Map.singleton docUri
                                [ J.TextEdit
                                    { _range = rangeToJSON (characterRangeToUtf16 txt deleteRange)
                                    , _newText = ""
                                    }
                                ])
                        , _documentChanges = Nothing
                        , _changeAnnotations = Nothing
                        }
                    , _command = Nothing
                    , _data_ = Nothing
                    }
                -- The commands locate the import from the position they are
                -- given, so pass the start of the overlapped import, not the
                -- raw selection start: a selection beginning in whitespace
                -- before the import must still work.
                metImports = importsMeeting backend txt selected
                onImport = not (null metImports)
                onHashedImport = any (hashedImport . snd) metImports
                J.Range startPos _ = selected
                importPosition = case metImports of
                    [] ->
                        startPos
                    _ ->
                        case fst (last metImports) of
                            range_ ->
                                case characterRangeToUtf16 txt range_ of
                                    Range (line_, col) _ ->
                                        J.Position (fromIntegral line_) (fromIntegral col)
                importPos = J.TextDocumentPositionParams
                    { _textDocument = J.TextDocumentIdentifier docUri
                    , _position = importPosition
                    }
                freezeAction =
                    importCommand "Freeze import" "dhall.server.freezeImport" importPos
                unfreezeAction =
                    importCommand "Unfreeze import" "dhall.server.unfreezeImport" importPos
                checkHashAction =
                    importCommand "Check import hash" "dhall.server.checkImportHash" importPos
                unfreezeAllAction = J.CodeAction
                    { _title = "Unfreeze all imports"
                    , _kind = Just J.CodeActionKind_RefactorRewrite
                    , _diagnostics = Nothing
                    , _isPreferred = Nothing
                    , _disabled = Nothing
                    , _edit = Nothing
                    , _command = Just J.Command
                        { _title = "Unfreeze all imports"
                        , _command = "dhall.server.unfreezeAllImports"
                        , _arguments = Just [Aeson.toJSON docUri]
                        }
                    , _data_ = Nothing
                    }
                -- Organize imports is offered for any cursor or selection in
                -- a file that has a bare-import let, including nested lets.
                -- The selection does not have to overlap the binding.
                organizeAction =
                    [ case outcome of
                        Left reason_ ->
                            disabledOrganize kind_ reason_
                        Right replacement ->
                            readyOrganize kind_ docUri txt replacement
                    | outcome <- maybeToList (organizeImports backend txt)
                    , kind_ <- actionKinds onlyKinds J.CodeActionKind_SourceOrganizeImports
                    ]
                inlineAction =
                    [ case outcome of
                        Left reason_ ->
                            disabledInline kind_ reason_
                        Right replacement ->
                            readyInline kind_ docUri txt replacement
                    | outcome <- maybeToList (inlineLet backend txt selected)
                    , kind_ <- actionKinds onlyKinds J.CodeActionKind_RefactorInline
                    ]
                offered =
                    [InR normalize | selectionParses]
                        ++ [InR extract | selectionParses]
                        ++ [InR explainAction | explainOffered]
                        ++ [InR (removeAction deleteRange) | deleteRange <- maybeToList removeOffered]
                        ++ [ InR action
                           | onImport
                           , action <- [freezeAction, unfreezeAction, unfreezeAllAction]
                           ]
                        ++ [InR checkHashAction | onHashedImport]
                        ++ map InR organizeAction
                        ++ map InR inlineAction
            respond (Right (InL offered))

-- | lsp-types 2.2 replaced the anonymous @"reason" row with this record.
--   LTS 22 (GHC 9.6) is still on lsp-types 2.1, which keeps the row.
#if MIN_VERSION_lsp_types(2,2,0)
disabledReason :: Text -> J.CodeActionDisabled
disabledReason = J.CodeActionDisabled
#else
disabledReason :: Text -> Rec ("reason" .== Text)
disabledReason reason_ = Label @"reason" .== reason_
#endif

-- | Lightbulb / Quick Fix asks for `quickfix` (or sends no filter).
--   Source Action and Shift+Alt+O ask for `source.organizeImports`.
--   Refactor > Inline asks for `refactor.inline`.  When the client does
--   not filter, both the canonical kind and Quick Fix are returned so
--   the action appears in either menu.
actionKinds :: Maybe [J.CodeActionKind] -> J.CodeActionKind -> [J.CodeActionKind]
actionKinds Nothing specific =
    [specific, J.CodeActionKind_QuickFix]
actionKinds (Just asked) specific =
    [ k
    | k <- [specific, J.CodeActionKind_QuickFix]
    , any (`kindMatches` k) asked
    ]

kindMatches :: J.CodeActionKind -> J.CodeActionKind -> Bool
kindMatches asked offered =
    asked == offered || kindPrefix (kindText asked) (kindText offered)

kindPrefix :: Text -> Text -> Bool
kindPrefix asked offered =
    asked == offered
        || (asked <> ".") `Text.isPrefixOf` (offered <> ".")

kindText :: J.CodeActionKind -> Text
kindText k =
    case Aeson.toJSON k of
        Aeson.String t -> t
        _ -> ""

disabledInline :: J.CodeActionKind -> Text -> J.CodeAction
disabledInline kind_ reason_ = J.CodeAction
    { _title = "Inline let: " <> reason_
    , _kind = Just kind_
    , _diagnostics = Nothing
    , _isPreferred = Nothing
    , _disabled = Just (disabledReason reason_)
    , _edit = Nothing
    , _command = Nothing
    , _data_ = Nothing
    }

readyInline :: J.CodeActionKind -> J.Uri -> Text -> Text -> J.CodeAction
readyInline kind_ docUri txt replacement =
    let lineCount = fromIntegral (length (Text.lines txt))
        _range = J.Range (J.Position 0 0) (J.Position lineCount 0)
        _newText = replacement
    in J.CodeAction
        { _title = "Inline let"
        , _kind = Just kind_
        , _diagnostics = Nothing
        , _isPreferred = Nothing
        , _disabled = Nothing
        , _edit = Just J.WorkspaceEdit
            { _changes = Just (Map.singleton docUri [J.TextEdit { _range, _newText }])
            , _documentChanges = Nothing
            , _changeAnnotations = Nothing
            }
        , _command = Nothing
        , _data_ = Nothing
        }

disabledOrganize :: J.CodeActionKind -> Text -> J.CodeAction
disabledOrganize kind_ reason_ = J.CodeAction
    { _title = "Organize imports"
    , _kind = Just kind_
    , _diagnostics = Nothing
    , _isPreferred = Nothing
    , _disabled = Just (disabledReason reason_)
    , _edit = Nothing
    , _command = Nothing
    , _data_ = Nothing
    }

readyOrganize :: J.CodeActionKind -> J.Uri -> Text -> Text -> J.CodeAction
readyOrganize kind_ docUri txt replacement =
    let lineCount = fromIntegral (length (Text.lines txt))
        _range = J.Range (J.Position 0 0) (J.Position lineCount 0)
        _newText = replacement
    in J.CodeAction
        { _title = "Organize imports"
        , _kind = Just kind_
        , _diagnostics = Nothing
        , _isPreferred = Nothing
        , _disabled = Nothing
        , _edit = Just J.WorkspaceEdit
            { _changes = Just (Map.singleton docUri [J.TextEdit { _range, _newText }])
            , _documentChanges = Nothing
            , _changeAnnotations = Nothing
            }
        , _command = Nothing
        , _data_ = Nothing
        }

importCommand :: Text -> Text -> J.TextDocumentPositionParams -> J.CodeAction
importCommand title_ command_ pos = J.CodeAction
    { _title = title_
    , _kind = Just J.CodeActionKind_RefactorRewrite
    , _diagnostics = Nothing
    , _isPreferred = Nothing
    , _disabled = Nothing
    , _edit = Nothing
    , _command = Just J.Command
        { _title = title_
        , _command = command_
        , _arguments = Just [Aeson.toJSON pos]
        }
    , _data_ = Nothing
    }

-- | Imports whose source span meets the selection, with their ranges.
--   Nested imports come innermost last.
importsMeeting :: ParserImplementation -> Text -> J.Range -> [(Range, Import)]
importsMeeting backend txt selected =
    case parse backend txt of
        Left _ ->
            []
        Right expr ->
            [ (exactRangeFromDhall txt src, imp)
            | Core.Note src (Core.Embed imp) <- universeOf Core.subExpressions expr
            , rangesMeet txt selected (exactRangeFromDhall txt src)
            ]

hashedImport :: Import -> Bool
hashedImport (Import (ImportHashed (Just _) _) _) = True
hashedImport _ = False

characterRange :: Text -> J.Range -> Range
characterRange txt selected =
    utf16RangeToCharacter txt (rangeFromJSON selected)

rangeFromJSON :: J.Range -> Range
rangeFromJSON (J.Range (J.Position x1 y1) (J.Position x2 y2)) =
    Range (fromIntegral x1, fromIntegral y1) (fromIntegral x2, fromIntegral y2)

rangesMeet :: Text -> J.Range -> Range -> Bool
rangesMeet txt selected range_ =
    rangesMeetRange (characterRange txt selected) range_

rangesMeetRange :: Range -> Range -> Bool
rangesMeetRange (Range startPos endPos) (Range left right) =
    startPos <= right && left <= endPos

watchedFilesHandler :: EvaluateSettings -> Handlers HandlerM
watchedFilesHandler evalSettings =
    LSP.notificationHandler SMethod_WorkspaceDidChangeWatchedFiles \notification -> do
        -- A file outside the editor changed. Drop cached imports so the next
        -- analysis reads them again, and recheck the documents that import it.
        modifySharedCache resetShared
        filesChanged evalSettings
            [ change_ ^. uri | change_ <- notification ^. params . changes ]

-- | `dhall/importSource`: contents of a decoded cached import, or a directory
--   listing of the on-disk mirror.  Editors that do not opt into
--   `dhall-import:` open that mirror as a `file://` URI instead.
importSourceHandler :: Handlers HandlerM
importSourceHandler =
    LSP.requestHandler (SMethod_CustomMethod (Proxy @"dhall/importSource")) \request respond ->
        handleErrorWithDefault respond Aeson.Null do
            let payload = request ^. params
            dir <- liftIO (getXdgDirectory XdgCache ("dhall-lsp" </> "sources"))
            liftIO (createDirectoryIfMissing True dir)
            entries <- liftIO (listDirectory dir)
            let wanted = requestedPath payload
                safe = case wanted of
                    Just entryName
                        | '/' `notElem` entryName
                        , entryName /= ".."
                        , not (null entryName) ->
                            Just entryName
                    _ -> Nothing
            body <- case safe of
                Nothing ->
                    return ("" :: Text)
                Just entryName ->
                    liftIO (Text.pack <$> readFile (dir </> entryName))
            respond
                (Right
                    (Aeson.object
                        [ "root" Aeson..= dir
                        , "entries" Aeson..= entries
                        , "text" Aeson..= body
                        ]
                    ))

requestedPath :: Aeson.Value -> Maybe String
requestedPath (Aeson.String pathText) = Just (Text.unpack pathText)
requestedPath _ = Nothing
