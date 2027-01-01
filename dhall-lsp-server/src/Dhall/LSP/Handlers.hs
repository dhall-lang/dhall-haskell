{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE CPP            #-}
{-# LANGUAGE DataKinds      #-}
{-# LANGUAGE MultiWayIf     #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE TypeOperators  #-}
{-# LANGUAGE ViewPatterns   #-}

{-# OPTIONS_GHC -Wno-unused-imports #-}

module Dhall.LSP.Handlers where

import Data.Void    (Void, absurd)
import Dhall        (EvaluateSettings)
import Dhall.Core
    ( Expr (Embed, ImportAlt, Note, Var)
    , Import (..)
    , ImportHashed (..)
    , ImportType (..)
    , Var (..)
    , headers
    , pretty
    )
import Dhall.Eval   (Quoted (..))
import Dhall.Import (chainedImport, localToPath)
import Dhall.Parser (Header, ParserImplementation, Src (..))

import Dhall.LSP.Backend.Completion
    ( Completion (..)
    , buildCompletionContext
    , completeEnvironmentImport
    , completeFromContext
    , completeLocalImport
    , completeProjections
    , completionQueryAt
    , expressionBefore
    )
import Dhall.LSP.Backend.Dhall
    ( Cache
    , FileIdentifier
    , canonicalLocalPath
    , childImport
    , emptyCache
    , fileIdentifierFromFilePath
    , fileIdentifierFromURI
    , identifierChained
    , importDigest
    , localDependencies
    , localImportPath
    , lookupCachedImport
    , load
    , loadCollected
    , fileIdentifierFromChained
    , parse
    , parseWithHeader
    , sharedStatus
    , typecheck
    , DhallError (..)
    )
import Dhall.LSP.Backend.Diagnostics
    ( Diagnosis (..)
    , Range (..)
    , clipUserText
    , diagnose
    , embedsWithRanges
    , positionToOffset
    , explain
    , characterRangeToUtf16
    , exactRangeFromDhall
    , parserPositionToCharacter
    , parserRangeToCharacter
    , rangeFromDhall
    , utf16PositionToCharacter
    , utf16RangeToCharacter
    )
import Dhall.LSP.Backend.Formatting
    ( cseOptionsFromServerConfig
    , formatExpr
    , formatExprWithHeader
    )
import Dhall.LSP.Backend.Freezing
    ( computeSemanticHash
    , getAllImportsWithHashPositions
    , getImportHashPosition
    , stripHash
    )
import Dhall.LSP.Backend.Linting     (Suggestion (..), lint, suggest)
import Dhall.LSP.Backend.Parsing     (binderExprFromText, getImportLink, namesBeingDefined)
import Dhall.LSP.Backend.Prefix
    ( BindingKey
    , bindingKeys
    , resumeTypingContext
    , reusablePrefix
    , singleCodeImport
    , topLets
    )
import Dhall.LSP.Backend.Remap       (Remap (..), remapBetween)
import Dhall.LSP.Backend.Typing
    ( annotateLetExpr
    , bindingScope
    , contextOf
    , exprAt
    , needsImport
    , needsUnavailable
    , normalizeScoped
    , selectionScope
    , typeAtExprWithContextBounded
    )
import Dhall.LSP.State

import Control.Applicative           ((<|>))
import Control.DeepSeq               (force)
import Control.Exception             (SomeAsyncException, SomeException, evaluate, fromException)
import Control.Lens                  (assign, modifying, over, toListOf, universeOf, use, (^.))
import Control.Monad                 (filterM, foldM, forM, forM_, guard)
import Control.Monad.Trans           (lift, liftIO)
import Control.Concurrent            (forkIO, threadDelay)
import Control.Monad                 (void, when)
import Control.Monad.Trans.Except    (catchE, throwE)
import Control.Monad.Trans.State.Strict (get)
import Data.IORef                    (IORef)
import Data.Int                      (Int32, Int64)
import Data.List.NonEmpty            (NonEmpty (..))
import Data.Maybe                    (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Aeson                    (FromJSON (..), Value (..))
import Data.Maybe                    (maybeToList)
import Data.Text                     (Text, isPrefixOf)
import Language.LSP.Protocol.Lens
    ( arguments
    , character
    , command
    , line
    , params
    , position
    , textDocument
    , uri
    )
import Language.LSP.Protocol.Message
    ( Method (..)
    , SMethod (..)
    , TRequestMessage
    )
import Language.LSP.Protocol.Types   hiding (Range (..))
import Language.LSP.Server           (Handlers, LspT)
import Unsafe.Coerce                 (unsafeCoerce)
import System.Directory
    ( XdgDirectory (..)
    , createDirectoryIfMissing
    , doesFileExist
    , getXdgDirectory
    )
import System.FilePath               (takeDirectory, takeFileName, (<.>), (</>))
import System.IO                     (hPutStrLn, stderr)
import qualified Control.Exception                as Exception
import qualified Control.Lens                     as Lens
import qualified Control.Monad.Catch              as MC
import qualified Control.Monad.Trans.Except       as Except
import qualified Control.Monad.Trans.State.Strict as State
import qualified Data.Aeson                       as Aeson
import qualified Data.ByteString                  as ByteString
import qualified Data.IORef                       as IORef
import qualified Data.List.NonEmpty               as NonEmpty
import qualified Data.Map.Strict                  as Map
import qualified Data.Set                         as Set
import qualified Dhall
import qualified Dhall.Bounded                   as Bounded
import qualified Dhall.Util                      as Util
import qualified Dhall.Core                       as Core
import qualified Dhall.Import                     as Import
import qualified Dhall.Map                        as Dhall.Map
import qualified Dhall.Pretty                     as Pretty
import qualified Dhall.TypeCheck                  as TypeCheck
import qualified Data.Text                   as Text
import qualified Data.Text.IO                as Text.IO
import qualified Language.LSP.Protocol.Types as LSP.Types
import qualified Language.LSP.Server         as LSP
import qualified Language.LSP.VFS            as LSP
import qualified Network.URI                 as URI
import qualified Network.URI.Encode          as URIEncode

#if MIN_VERSION_lsp(2,4,0)
import qualified Data.Text.Utf16.Rope.Mixed as Rope
#else
import qualified Data.Text.Utf16.Rope as Rope
#endif

liftLSP :: LspT ServerConfig IO a -> HandlerM a
liftLSP m = lift (lift m)

-- | The remote-import policy from the current client configuration.
--   Read here, rather than from the 'EvaluateSettings' captured at startup,
--   so didChangeConfiguration is honored.
remoteImportModeFromConfig :: HandlerM Import.RemoteImportMode
remoteImportModeFromConfig = do
    ServerConfig { noRemote } <- liftLSP LSP.getConfig
    return $
        if noRemote
            then Import.RejectRemoteImports
            else Import.AllowRemoteImports

-- | Parser implementation from the current client configuration.
askParserImplementation :: HandlerM ParserImplementation
askParserImplementation =
    fmap parserImplementationFromConfig (liftLSP LSP.getConfig)

-- | Parse buffer text with the configured parser.
parseDoc :: Text -> HandlerM (Either DhallError (Expr Src Import))
parseDoc txt = do
    backend <- askParserImplementation
    return (parse backend txt)

-- | Parse buffer text and its header with the configured parser.
parseDocWithHeader
    :: Text -> HandlerM (Either DhallError (Header, Expr Src Import))
parseDocWithHeader txt = do
    backend <- askParserImplementation
    return (parseWithHeader backend txt)

-- | Drop import results and per-file analysis made under the previous parser
--   or remote-import policy, then recheck every open file.  'getConfig' already
--   has the new choice.
refreshAfterSettingsChange :: EvaluateSettings -> HandlerM ()
refreshAfterSettingsChange settings = do
    modifySharedCache resetShared
    sourcesRef <- use importSources
    liftIO $ IORef.writeIORef sourcesRef Map.empty
    docs <- use documents
    liftIO (forgetAnalyses docs)
    uris <- liftIO (Map.keys <$> readDocuments docs)
    forM_ uris (diagnosticsHandler settings)

-- | Files changed on disk.  Forget what was loaded from them and recheck the
--   open documents that import them.
filesChanged :: EvaluateSettings -> [Uri] -> HandlerM ()
filesChanged settings changed = do
    let paths = mapMaybe uriToFilePath changed
    canonical <- liftIO (mapM canonicalLocalPath paths)
    forM_ (paths ++ canonical) invalidateImportPath
    docs <- use documents
    snaps <- liftIO (readDocuments docs)
    -- A document whose analysis is still running may have read the old file,
    -- and its imports are not known yet.
    let affected snap =
            snapDependenciesUnknown snap
                || any (`Set.member` snapDependencies snap) canonical
        uris = Map.keys (Map.filter affected snaps)
    liftIO (revokeAnalyses docs uris)
    sourcesRef <- use importSources
    sources <- liftIO (IORef.readIORef sourcesRef)
    kept <- liftIO $ filterM (keepSource canonical) (Map.toList sources)
    liftIO (IORef.writeIORef sourcesRef (Map.fromList kept))
    forM_ uris (diagnosticsHandler settings)
  where
    keepSource canonical (chained, _) =
        case localImportPath chained of
            Nothing ->
                return True
            Just getPath -> do
                resolved <- getPath >>= canonicalLocalPath
                return (resolved `notElem` canonical)

formatLogMessage :: Dhall.LogPhase -> Text -> Text
formatLogMessage phase msg = Util.logPrefix phase <> msg

sendLogMessage :: Text -> LspT ServerConfig IO ()
sendLogMessage _message = do
    let _type_ = MessageType_Log
    LSP.sendNotification SMethod_WindowLogMessage LogMessageParams{..}

phaseEnabled :: Dhall.LogPhase -> ServerConfig -> Bool
phaseEnabled Dhall.LogImport    = logImport
phaseEnabled Dhall.LogTypecheck = logTypecheck
phaseEnabled Dhall.LogNF        = logNF

-- | Configure 'EvaluateSettings' with the client's logging preferences and
--   send progress logs to both the LSP client and the server log sink.
settingsWithLogging :: EvaluateSettings -> HandlerM EvaluateSettings
settingsWithLogging settings = do
    cfg@ServerConfig { logImport, logTypecheck, logNF } <- liftLSP LSP.getConfig
    envRef <- use lspEnv
    let flags = Dhall.defaultLogFlags
            { Dhall._logImport = logImport
            , Dhall._logTypecheck = logTypecheck
            , Dhall._logNF = logNF
            }
        existingReport = Lens.view Dhall.reportLog settings
        report phase msg = do
            existingReport phase msg
            menv <- IORef.readIORef envRef
            forM_ menv $ \env ->
                LSP.runLspT env (sendLogMessage (formatLogMessage phase msg))
    return
        ( Lens.set Dhall.logFlags flags
        . Lens.set Dhall.reportLog report
        . Lens.set Dhall.parserImplementation (parserImplementationFromConfig cfg)
        $ settings
        )

logWithSettings :: EvaluateSettings -> Dhall.LogPhase -> Text -> HandlerM ()
logWithSettings settings phase msg = do
    cfg <- liftLSP LSP.getConfig
    when (phaseEnabled phase cfg) $
        liftIO (Lens.view Dhall.reportLog settings phase msg)

-- | A helper function to query haskell-lsp's VFS.
tryReadUri :: Uri -> HandlerM (Maybe Text)
tryReadUri uri_ = do
  mVirtualFile <- liftLSP (LSP.getVirtualFile (LSP.Types.toNormalizedUri uri_))
  return $ case mVirtualFile of
#if MIN_VERSION_lsp(2,8,0)
    Just (LSP.VirtualFile _ _ rope _) -> Just (Rope.toText rope)
#else
    Just (LSP.VirtualFile _ _ rope) -> Just (Rope.toText rope)
#endif
    Nothing -> Nothing

-- | Like `tryReadUri`, but fails if the URI was not found.
readUri :: Uri -> HandlerM Text
readUri uri_ = do
  mText <- tryReadUri uri_
  case mText of
    Just text -> return text
    Nothing ->
      throwE (Error, "Could not find " <> Text.pack (show uri_) <> " in VFS.")

-- | Load the buffer for typing or scoped evaluation.  A missing import
--   becomes a hole rather than aborting.
loadForTyping :: EvaluateSettings -> Uri -> HandlerM (Maybe PartialDocument)
loadForTyping settings uri_ = do
    txt <- readUri uri_
    parsedCurrent <- parseDoc txt
    case parsedCurrent of
        Right parsed ->
            tryLoadForTyping settings uri_ parsed
        Left _ -> do
            docs <- use documents
            snap <- liftIO (lookupDocument docs uri_)
            case snap >>= snapLastGood of
                Just good -> do
                    parsedGood <- parseDoc good
                    case parsedGood of
                        Right parsed ->
                            tryLoadForTyping settings uri_ parsed
                        Left _ ->
                            return Nothing
                Nothing ->
                    return Nothing

tryLoadForTyping
    :: EvaluateSettings -> Uri -> Expr Src Import -> HandlerM (Maybe PartialDocument)
tryLoadForTyping settings uri_ parsed = do
    txt <- readUri uri_
    docs <- use documents
    snap <- liftIO (lookupDocument docs uri_)
    case snap of
        Just current
            | snapText current == txt
            , Just resolved <- snapResolved current ->
                return (Just resolved)
        _ -> do
            fileIdentifier <- fileIdentifierFromUri uri_
            checkout <- checkoutImportCache
            negative <- use negativeImports
            remoteImportMode <- remoteImportModeFromConfig
            settings' <- settingsWithLogging settings
            logWithSettings settings' Dhall.LogImport ("Resolving imports for " <> getUri uri_)
            loaded <- liftIO $ loadCollected settings' remoteImportMode fileIdentifier parsed (checkoutCache checkout) negative
            case loaded of
                Left _ ->
                    return Nothing
                Right (cache', expr, collected, _) -> do
                    commitImportCache checkout cache'
                    return (Just (PartialDocument expr (fillImportHoles collected expr)))

-- helper
fileIdentifierFromUri :: Uri -> HandlerM FileIdentifier
fileIdentifierFromUri uri_ = do
  originsRef <- use mirrorOrigins
  origins <- liftIO (IORef.readIORef originsRef)
  case listToMaybe [ chained | key <- mirrorKeys uri_, Just chained <- [Map.lookup key origins] ] of
    Just chained ->
      return (fileIdentifierFromChained chained)
    Nothing ->
      let mFileIdentifier = fmap fileIdentifierFromFilePath (uriToFilePath uri_)
                            <|> (do uri' <- (URI.parseURI . Text.unpack . getUri) uri_
                                    fileIdentifierFromURI uri')
      in case mFileIdentifier of
        Just fileIdentifier -> return fileIdentifier
        Nothing -> throwE (Error, getUri uri_ <> " is not a valid name for a dhall file.")

-- | Cache path or 'dhall-import:' file name under which a mirror was published.
mirrorKeys :: Uri -> [FilePath]
mirrorKeys uri_
    | Just rest <- Text.stripPrefix "dhall-import:" (getUri uri_) =
        [takeFileName (Text.unpack (Text.dropWhile (== '/') rest))]
    | Just path <- uriToFilePath uri_ =
        [path]
    | otherwise =
        []

-- helper
rangeToJSON :: Range -> LSP.Types.Range
rangeToJSON (Range (x1,y1) (x2,y2)) =
    LSP.Types.Range
      (Position (fromIntegral x1) (fromIntegral y1))
      (Position (fromIntegral x2) (fromIntegral y2))

-- helper
rangeFromJSON :: LSP.Types.Range -> Range
rangeFromJSON (LSP.Types.Range (Position x1 y1) (Position x2 y2)) =
    Range (fromIntegral x1, fromIntegral y1) (fromIntegral x2, fromIntegral y2)

-- helper
rangesOverlap :: Range -> Range -> Bool
rangesOverlap (Range left1 right1) (Range left2 right2) =
    left1 <= right2 && left2 <= right1

-- | Render a type hover.
typeToHover
    :: Int
    -> Maybe Core.CSEOptions
    -> Maybe Src
    -> Quoted (Expr Src Void)
    -> Hover
typeToHover maxOutputSize cseOpts _mSrc quoted = Hover{ _contents, _range }
  where
    _range = Nothing
    rendered = case quoted of
        QuotedCut ->
            Bounded.cutoffDisplay (Just maxOutputSize)
        QuotedComplete typ ->
            case Bounded.prettyBounded
                    maxOutputSize
                    (Pretty.prettyCharacterSet Pretty.Unicode (Core.prettyWithCSE cseOpts typ)) of
                Bounded.Complete text -> text
                Bounded.Truncated text -> text
    _contents = InL (mkPlainText rendered)

-- | Completion type details use the same output cap as hover.
completionDetail
    :: Int
    -> Maybe Core.CSEOptions
    -> Expr Src Void
    -> Text
completionDetail maxOutputSize cseOpts typ =
    case Bounded.prettyBounded
            maxOutputSize
            (Pretty.prettyCharacterSet Pretty.Unicode (Core.prettyWithCSE cseOpts typ)) of
        Bounded.Complete text -> text
        Bounded.Truncated text -> text

-- | The source text covered by a range.
sliceInRange :: Text -> Range -> Text
sliceInRange source (Range left right) =
    Text.take (max 0 (to - from)) (Text.drop from source)
  where
    from = positionToOffset source left
    to = positionToOffset source right

-- | Show a hover over @range_@.
hoverOver :: Range -> Hover -> Hover
hoverOver range_ Hover{ _contents = contents } =
    Hover{ _contents = contents, _range = Just (rangeToJSON range_) }

-- | Type of the expression at @pos@ of @current@, answered from an expression
--   whose text is @fromText@.  @remap@ translates between the two, and the
--   source slice the answer is about has to be the same in both.
hoverFromExpr
    :: Int
    -> Maybe Core.CSEOptions
    -> Remap
    -> (Int, Int)
    -> Text
    -> Text
    -> TypeCheck.TypingContext Src
    -> Expr Src Void
    -> Maybe Hover
hoverFromExpr maxOutputSize cseOpts Remap{ toEarlier, toCurrent } pos fromText current ctx expr = do
    originPos <- toEarlier pos
    case typeAtExprWithContextBounded fromText quoteBudget ctx originPos expr of
        Right (Just src, quoted)
            | let range_ = exactRangeFromDhall fromText src
            , Just now <- toCurrent range_
            , sliceInRange fromText range_ == sliceInRange current now ->
                Just (hoverOver (characterRangeToUtf16 current now) (typeToHover maxOutputSize cseOpts Nothing quoted))
        Right (Nothing, quoted) ->
            Just (typeToHover maxOutputSize cseOpts Nothing quoted)
        _ ->
            Nothing
  where
    -- CSE runs on the inferred type.  A quote budget here would compact
    -- a prefix of that type and could hide the rest without an ellipsis.
    -- The cap is applied to the rendered text instead.  With CSE off,
    -- quoting still stops early and the cutoff is shown.
    quoteBudget = case cseOpts of
        Just _ -> Nothing
        Nothing -> Just maxOutputSize

-- | Type hover over the last text that parsed, used while the current
--   buffer has a syntax error.  Only answers when the hovered expression's
--   source slice is unchanged in the current text, so the type still
--   describes the code under the cursor.
lastGoodTypeHover
    :: EvaluateSettings -> Uri -> (Int, Int) -> Text -> HandlerM (Maybe Hover)
lastGoodTypeHover settings uri_ pos current = do
    docs <- use documents
    snap <- liftIO (lookupDocument docs uri_)
    case snap >>= snapLastGood of
        Just good | good /= current -> do
            parsedGood <- parseDoc good
            case parsedGood of
                Left _ ->
                    return Nothing
                Right parsed ->
                    typeHoverFrom settings uri_ pos good current parsed
        _ ->
            return Nothing

currentTypeHover
    :: EvaluateSettings -> Uri -> (Int, Int) -> Text -> HandlerM (Maybe Hover)
currentTypeHover settings uri_ pos current = do
    parsedCurrent <- parseDoc current
    case parsedCurrent of
        Left _ ->
            return Nothing
        Right parsed ->
            typeHoverFrom settings uri_ pos current current parsed

-- | Hover at @pos@ of @current@, answered from @parsed@, the parse of
--   @fromText@.
typeHoverFrom
    :: EvaluateSettings
    -> Uri
    -> (Int, Int)
    -> Text
    -> Text
    -> Expr Src Import
    -> HandlerM (Maybe Hover)
typeHoverFrom settings uri_ pos fromText current parsed = do
    cfg@ServerConfig { maxOutputSize } <- liftLSP LSP.getConfig
    let cseOpts = cseOptionsFromServerConfig cfg
        remap = remapBetween fromText current
    loaded <- tryLoadForTyping settings uri_ parsed
    cache <- readImportCache
    fileId <- fileIdentifierFromUri uri_
    -- Walk from an empty context.  Seeding the prefix and then entering those
    -- bindings again would make an out-of-scope @x\@1@ look bound.
    let context = TypeCheck.emptyTypingContext
    return
        (   hoverCachedImport maxOutputSize cseOpts remap pos fromText current parsed fileId cache
        <|> (   loaded
            >>= hoverFromExpr maxOutputSize cseOpts remap pos fromText current context
                    . partialView
            )
        )

-- | When the cursor is on an import, show that import's cached type.
hoverCachedImport
    :: Int
    -> Maybe Core.CSEOptions
    -> Remap
    -> (Int, Int)
    -> Text
    -> Text
    -> Expr Src Import
    -> FileIdentifier
    -> Cache
    -> Maybe Hover
hoverCachedImport maxOutputSize cseOpts Remap{ toEarlier, toCurrent } pos fromText current parsed fileId cache =
    listToMaybe
        [ hoverOver (characterRangeToUtf16 current now)
            (typeToHover maxOutputSize cseOpts Nothing (QuotedComplete (Core.renote typ)))
        | originPos <- maybeToList (toEarlier pos)
        , (range_, imp) <- embedsWithRanges fromText parsed
        , rangesOverlap range_ (Range originPos originPos)
        , Just now <- [toCurrent range_]
        , Just (typ, _) <- [lookupCachedImport fileId cache imp]
        ]

hoverHandler :: EvaluateSettings -> Handlers HandlerM
hoverHandler settings =
    LSP.requestHandler SMethod_TextDocumentHover \request respond -> handleErrorWithDefault respond (InR LSP.Types.Null) do
        let uri_ = request^.params.textDocument.uri

        txt <- readUri uri_
        let Position{ _line = fromIntegral -> line0, _character = fromIntegral -> col0 } = request^.params.position
            (_line, _character) = utf16PositionToCharacter txt (line0, col0)
        fromCurrent <- currentTypeHover settings uri_ (_line, _character) txt
        mHover <- case fromCurrent of
            Just hover ->
                return (Just hover)
            Nothing ->
                lastGoodTypeHover settings uri_ (_line, _character) txt
        respond (Right (maybeToNull mHover))

documentLinkHandler :: Handlers HandlerM
documentLinkHandler =
    LSP.requestHandler SMethod_TextDocumentDocumentLink \request respond -> handleErrorWithDefault respond (InL []) do
        let uri_ = request^.params.textDocument.uri

        originsRef <- use mirrorOrigins
        origins <- liftIO (IORef.readIORef originsRef)
        let mOrigin = listToMaybe
                [ chained
                | key <- mirrorKeys uri_
                , Just chained <- [Map.lookup key origins]
                ]
        path <- case (mOrigin, uriToFilePath uri_) of
            (Just _, _) ->
                return "."
            (_, Just p) ->
                return p
            (Nothing, Nothing) ->
                throwE (Log, "Could not process document links; failed to convert URI to file path.")

        txt <- readUri uri_

        -- A syntax error has no AST.  Navigation already reuses the last
        -- buffer that parsed; document links do the same.
        parsedCurrent <- parseDoc txt
        source <- case parsedCurrent of
            Right _ ->
                return txt
            Left _ -> do
                docs <- use documents
                snap <- liftIO (lookupDocument docs uri_)
                return (fromMaybe txt (snap >>= snapLastGood))

        parsedSource <- parseDoc source
        case parsedSource of
            Left _ ->
                respond (Right (InL []))
            Right expr -> do
                let Remap{ toCurrent } = remapBetween source txt
                    imports =
                        [ (characterRangeToUtf16 txt now, imp)
                        | Note src (Embed imp) <- universeOf Core.subExpressions expr
                        , let range_ = exactRangeFromDhall source (getImportLink src)
                        , Just now <- [toCurrent range_]
                        ]

                let basePath = takeDirectory path

                -- A mirror is the text of some other import.  Links chain onto that
                -- import, so ./Bool/package.dhall inside the Prelude stays on the
                -- Prelude's location.
                let adjust imp = case mOrigin of
                        Just parent ->
                            chainedImport parent <> imp
                        Nothing ->
                            imp

                let go :: (Range, Import) -> IO [DocumentLink]
                    go (range_, Import (ImportHashed _ (Local prefix file)) _) = do
                      filePath <- localToPath prefix file
                      let filePath' = basePath </> filePath  -- absolute file path
                      let _range = rangeToJSON range_
#if MIN_VERSION_lsp(2,5,0)
                      let _target = Just (filePathToUri filePath')
#else
                      let _target = Just (getUri (filePathToUri filePath'))
#endif
                      let _tooltip = Nothing
                      let _data_ = Nothing
                      return [DocumentLink {..}]

                    go (range_, Import (ImportHashed _ (Remote url)) _) = do
                      let _range = rangeToJSON range_
                      let url' = url { headers = Nothing }
#if MIN_VERSION_lsp(2,5,0)
                      let _target = Just (Uri (pretty url'))
#else
                      let _target = Just (pretty url')
#endif
                      let _tooltip = Nothing
                      let _data_ = Nothing
                      return [DocumentLink {..}]

                    go _ = return []

                links <- liftIO $ mapM go (map (\(range_, imp) -> (range_, adjust imp)) imports)
                respond (Right (InL (concat links)))


-- | Log line for a document whose links could not be extracted: names the
--   document and where the parse failed.
documentLinkParseError :: Uri -> DhallError -> Text
documentLinkParseError uri_ err =
    "Could not process document links for "
        <> getUri uri_
        <> "; did not parse"
        <> location
        <> ": "
        <> message
  where
    firstDiagnosis = listToMaybe (diagnose Nothing err)
    location = case firstDiagnosis of
        Just (Diagnosis _ (Just (Range (line_, col) _)) _) ->
            " at line " <> Text.pack (show (line_ + 1)) <> ", column " <> Text.pack (show (col + 1))
        _ ->
            ""
    message = maybe "" (\(Diagnosis _ _ text_) -> text_) firstDiagnosis

-- | Analyse the current text of a document and publish what was found.
diagnosticsHandler :: EvaluateSettings -> Uri -> HandlerM ()
diagnosticsHandler settings _uri = do
  started <- startAnalysis _uri
  forM_ started (diagnoseDocument settings _uri)

-- | Number a new analysis of the document's current text.
startAnalysis :: Uri -> HandlerM (Maybe DocSnap)
startAnalysis _uri = do
  mFile <- liftLSP (LSP.getVirtualFile (LSP.Types.toNormalizedUri _uri))
  mTxt <- tryReadUri _uri
  case (,) <$> mFile <*> mTxt of
    Just (file, txt) -> do
      docs <- use documents
      let version = LSP.virtualFileVersion file
      liftIO (Just <$> beginAnalysis docs _uri (Just version) txt)
    Nothing -> do
      liftIO $ hPutStrLn stderr
        (  "Warning: asked to analyse a URI not present in VFS (missing prior didOpen?): "
        <> Text.unpack (getUri _uri)
        )
      return Nothing

-- | A failed import, underlined at the import of this document that led to it.
--   A failure inside an imported file is also located in that file.
collectedDiagnostic
    :: Uri
    -> Text
    -> FileIdentifier
    -> Cache
    -> Expr Src Import
    -> Map.Map Import.Chained Import.ResolvedImportSource
    -> Import.CollectedImportError
    -> IO Diagnostic
collectedDiagnostic docUri txt file cache parsed sources err =
    case reverse (NonEmpty.init stack) of
        [] ->
            return (diagnostic (characterRangeToUtf16 txt (exactRangeFromDhall txt (Import.collectedSrc err))) Nothing)
        written : _ -> do
            -- 'written' is the import in this document.  If it cannot be found,
            -- say through custom headers, underline the start of the file.
            let site =
                    case Import.collectedRootSrc err of
                        Just src ->
                            exactRangeFromDhall txt src
                        Nothing ->
                            fromMaybe (Range (0, 0) (0, 0)) $ listToMaybe
                                [ exactRangeFromDhall txt src
                                | Note src (Embed imp) <- universeOf Core.subExpressions parsed
                                , childImport file cache imp == written
                                ]
            nestedUri <- importUri nested
            failedAt <- nestedFailedRange sources nested (Import.collectedSrc err)
            let location = case nestedUri of
                    Just uri_ -> Location uri_ (rangeToJSON failedAt)
                    Nothing -> Location docUri (rangeToJSON (characterRangeToUtf16 txt site))
                related =
                    DiagnosticRelatedInformation
                        { _location = location
                        , _message =
                            "Inside imported file: "
                                <> Text.intercalate " <- "
                                    (map chainText (NonEmpty.init stack))
                        }
            return (diagnostic (characterRangeToUtf16 txt site) (Just [related]))
  where
    stack = Import.collectedStack err
    nested = NonEmpty.head stack

    diagnostic range_ _relatedInformation =
        let _range = rangeToJSON range_
            _severity = Just DiagnosticSeverity_Error
            _source = Just "Dhall.Import"
            _code = Nothing
            _codeDescription = Nothing
            _tags = Nothing
            _message =
                clipUserText
                    (Text.pack
                        (concatMap
                            Import.plainShowImportError
                            (Import.collectedErrors err)))
            _data_ = Nothing
        in Diagnostic {..}

    chainText chained = pretty (Import.chainedImport chained)

-- | UTF-16 range of a failure inside an imported file.
--
--   The collected span is in that file, so the conversion needs the nested
--   source.  A local file can be read again when the load did not keep its
--   text, as after a cache hit.
nestedFailedRange
    :: Map.Map Import.Chained Import.ResolvedImportSource
    -> Import.Chained
    -> Src
    -> IO Range
nestedFailedRange sources chained src = do
    nestedText <- nestedSourceText sources chained
    return $ case nestedText of
        Just text ->
            characterRangeToUtf16 text (exactRangeFromDhall text src)
        Nothing ->
            -- Without the nested source, parser columns are the only span
            -- available.  Tabs and wide characters can shift that range.
            rangeFromDhall src

-- | Source text of a nested import, from the load or from a local file.
nestedSourceText
    :: Map.Map Import.Chained Import.ResolvedImportSource
    -> Import.Chained
    -> IO (Maybe Text)
nestedSourceText sources chained =
    case Map.lookup chained sources >>= Import.resolvedSourceText of
        Just text ->
            return (Just text)
        Nothing ->
            case localImportPath chained of
                Nothing ->
                    return Nothing
                Just getPath -> do
                    path <- getPath
                    exists <- doesFileExist path
                    if exists
                        then Just <$> Text.IO.readFile path
                        else return Nothing

-- | A semantic-cache entry as text, cut off at @maxOutputSize@.
renderDecoded :: Int -> Maybe Core.CSEOptions -> Core.Expr Void Void -> Text
renderDecoded maxOutputSize cseOpts expr =
    let noted =
            Core.prettyWithCSE cseOpts (Core.renote expr :: Expr Src Void)
        doc = Pretty.prettyCharacterSet Pretty.Unicode noted
    in case Bounded.prettyBounded maxOutputSize doc of
        Bounded.Complete rendered ->
            rendered
        Bounded.Truncated rendered ->
            rendered

-- | A file name for a preview of the import that @key@ identifies.
fileName :: Text -> FilePath
fileName key =
    show (foldl (\n c -> n * 33 + fromEnum c) (5381 :: Int) (Text.unpack key))
        ++ ".dhall"

-- | Where an import can be opened, if it is a file or a URL.
importUri :: Import.Chained -> IO (Maybe Uri)
importUri chained =
    case localImportPath chained of
        Just path ->
            Just . filePathToUri <$> path
        Nothing ->
            return $ case importType (importHashed (chainedImport chained)) of
                Remote url -> Just (Uri (pretty url { headers = Nothing }))
                _ -> Nothing

-- | Type-check top-level lets one at a time.
--
--   A prefix of bindings whose names and denoted values match the previous
--   analysis reuses that typing context.  Each binding that fails contributes
--   its own error.  A failed import with a known type is bound as that type.
--   A failed Code import becomes 'Sort', so bindings that do not use it can
--   still be checked.
typecheckCollected
    :: [Import.CollectedImportError]
    -> Expr Src Import.ImportHole
    -> Expr Src Import
    -> [(BindingKey, TypeCheck.TypingContext Src)]
    -- ^ The prefix the previous analysis checked
    -> FileIdentifier
    -> Cache
    -> IO ([DhallError], [(BindingKey, TypeCheck.TypingContext Src)])
typecheckCollected collected expr parsed previous fileId cache = do
    let erased = fillImportHoles collected expr
        parsedBinds = alignParsedBinds parsed erased
        (_, parsedRest) = topLets parsed
        -- The resolved expression can have lets that this file does not,
        -- and those have no key.
        keys =
            bindingKeys (importDigest fileId cache) parsed ++ repeat Nothing
        knownHoles =
            Set.fromList
                [ Import.collectedHole err
                | err <- collected
                , isJust (Import.collectedKnownType err)
                ]
    (errs, prefix) <-
        checkLets fileId cache parsedBinds parsedRest previous keys erased expr knownHoles
    pure (map ErrorTypecheck errs, prefix)

-- | Replace each import hole with a typed placeholder.  A hole whose
--   type is unknown becomes 'Sort', which cannot be used as a value, so
--   later typing skips that binding instead of inventing a type.
fillImportHoles
    :: [Import.CollectedImportError]
    -> Expr Src Import.ImportHole
    -> Expr Src Void
fillImportHoles collected expr =
    unsafeCoerce (eraseHoles expr)
  where
    knownTypes =
        Map.fromList
            [ (Import.collectedHole err, known)
            | err <- collected
            , Just known <- [Import.collectedKnownType err]
            ]

    eraseHoles (Core.Embed hole) =
        case Map.lookup hole knownTypes of
            Just known ->
                knownValue known
            Nothing ->
                unsafeCoerce (Core.Const Core.Sort :: Expr Src Void)
    eraseHoles (Core.Note src child) =
        Core.Note src (eraseHoles child)
    eraseHoles other =
        over Core.subExpressions eraseHoles other

    knownValue Import.KnownText =
        unsafeCoerce (Core.TextLit (Core.Chunks [] "") :: Expr Src Void)
    knownValue Import.KnownBytes =
        unsafeCoerce (Core.BytesLit ByteString.empty :: Expr Src Void)
    knownValue Import.KnownLocation =
        unsafeCoerce
            (Core.Field
                (Core.Union
                    (Dhall.Map.fromList
                        [ ("Environment", Just Core.Text)
                        , ("Remote", Just Core.Text)
                        , ("Local", Just Core.Text)
                        , ("Missing", Nothing)
                        ]))
                (Core.FieldSelection Nothing "Missing" Nothing)
                :: Expr Src Void)

-- | Pair each resolved top-level binding with the corresponding parsed
--   binding when present.  Import-only files have no parsed lets even though
--   the resolved expression contains the imported module's bindings.
alignParsedBinds
    :: Expr Src Import
    -> Expr Src Void
    -> [(Text, Maybe (Maybe Src, Expr Src Import), Expr Src Import)]
alignParsedBinds parsed erased =
    let (parsedBinds, _) = topLets parsed
        (erasedBinds, _) = topLets erased
    in [ if i < length parsedBinds
            then parsedBinds !! i
            else erasedBindAsParsed (erasedBinds !! i)
       | i <- [0 .. length erasedBinds - 1]
       ]
  where
    erasedBindAsParsed (name, ann, value) =
        (name, fmap (fmap unsafeCoerce) ann, unsafeCoerce value)

-- | Check the top-level bindings of a resolved expression, then its body.
--
--   A binding that fails stays in scope, and later bindings that do not use
--   it are still checked.  Also returns the context after each leading
--   binding that checked and has a key, for the next analysis to reuse.
checkLets
    :: FileIdentifier
    -> Cache
    -> [(Text, Maybe (Maybe Src, Expr Src Import), Expr Src Import)]
    -> Expr Src Import
    -> [(BindingKey, TypeCheck.TypingContext Src)]
    -> [Maybe BindingKey]
    -> Expr Src Void
    -> Expr Src Import.ImportHole
    -> Set.Set Import.ImportHole
    -- ^ Holes whose type is known.  Any other hole is left unchecked.
    -> IO ( [TypeCheck.TypeError Src Void]
          , [(BindingKey, TypeCheck.TypingContext Src)]
          )
checkLets fileId cache parsedBinds parsedRest previous keys expr holes knownHoles = do
    let (binds, rest) = topLets expr
        (holeBinds, holeRest) = topLets holes
        reused = reusablePrefix previous (take (length binds) keys)
        skip = drop (length reused)
        keepName name ann accCtx = case ann of
            Just (_, typ) ->
                case TypeCheck.extendBinder name typ accCtx of
                    Right ctx'' -> ctx''
                    Left _ -> TypeCheck.extendSlot name accCtx
            Nothing ->
                TypeCheck.extendSlot name accCtx
    let step (accCtx, recording, accPrefix, accErrs, skipped) ((name, ann, value), key, (_, _, parsedValue), holeBind) = do
            let unknownHere = case holeBind of
                    Just (_, holeAnn, holeValue) ->
                        containsUnknown knownHoles holeValue
                            || maybe False (containsUnknown knownHoles . snd) holeAnn
                    Nothing ->
                        False
                usesSkippedHere =
                    usesSkipped skipped value
                        || maybe False (usesSkipped skipped . snd) ann
            if unknownHere || usesSkippedHere
                then
                    pure (keepName name ann accCtx, False, accPrefix, accErrs, Set.insert name skipped)
                else do
                    extended <- extendTopLevelLet fileId cache parsedValue name ann value accCtx
                    pure $
                        case extended of
                            Right ctx'
                                | recording, Just known <- key ->
                                    (ctx', True, (known, ctx') : accPrefix, accErrs, Set.delete name skipped)
                                | otherwise ->
                                    (ctx', False, accPrefix, accErrs, Set.delete name skipped)
                            Left err ->
                                -- Keep the name in scope so later uses do not bind
                                -- an outer shadow.  Prefer the annotation when it is
                                -- a type; otherwise keep a slot.  Later bindings
                                -- that do not use this name are still checked.
                                (keepName name ann accCtx, False, accPrefix, err : accErrs, Set.insert name skipped)
    (ctx, _, recorded, errs, skipped) <-
        foldM
            step
            (resumeTypingContext previous (take (length binds) keys), True, [], [], Set.empty)
            (skip (zip4 binds keys parsedBinds (map Just holeBinds ++ repeat Nothing)))
    restErrs <-
        if not (containsUnknown knownHoles holeRest) && not (usesSkipped skipped rest)
            then checkRest cache ctx parsedRest rest
            else pure []
    pure (reverse (restErrs ++ errs), reused ++ reverse recorded)

-- | A hole is unknown when its type was not recorded.  Nested failures can
--   embed a hole that is absent from the collected error list.
containsUnknown :: Set.Set Import.ImportHole -> Expr Src Import.ImportHole -> Bool
containsUnknown knownHoles expr =
    any (`Set.notMember` knownHoles) (holesIn expr)
  where
    holesIn (Core.Embed hole) =
        [hole]
    holesIn (Core.Note _ child) =
        holesIn child
    holesIn other =
        concatMap holesIn (toListOf Core.subExpressions other)

-- | Whether @expr@ refers to a skipped top-level name.  A nested binder of
--   the same name hides that outer name.
usesSkipped :: Set.Set Text -> Expr Src Void -> Bool
usesSkipped skipped = go Set.empty
  where
    go bound expr =
        case expr of
            Core.Note _ child ->
                go bound child
            Var (V name _) ->
                Set.member name skipped && Set.notMember name bound
            Core.Lam _ Core.FunctionBinding { Core.functionBindingVariable = name, Core.functionBindingAnnotation = typ } body ->
                go bound typ || go (Set.insert name bound) body
            Core.Pi _ name typ body ->
                go bound typ || go (Set.insert name bound) body
            Core.Let Core.Binding { Core.variable = name, Core.annotation = ann, Core.value = value } body ->
                maybe False (go bound . snd) ann
                    || go bound value
                    || go (Set.insert name bound) body
            other ->
                any (go bound) (toListOf Core.subExpressions other)

zip4 :: [a] -> [b] -> [c] -> [d] -> [(a, b, c, d)]
zip4 (a : as) (b : bs) (c : cs) (d : ds) =
    (a, b, c, d) : zip4 as bs cs ds
zip4 _ _ _ _ =
    []

checkRest
    :: Cache
    -> TypeCheck.TypingContext Src
    -> Expr Src Import
    -> Expr Src Void
    -> IO [TypeCheck.TypeError Src Void]
checkRest _cache ctx _parsedRest rest =
    pure (inlinedRestErrors ctx rest)

inlinedRestErrors
    :: TypeCheck.TypingContext Src
    -> Expr Src Void
    -> [TypeCheck.TypeError Src Void]
inlinedRestErrors ctx rest =
    case TypeCheck.typeWithContext ctx rest of
        Left err -> [err]
        Right _ -> []

extendTopLevelLet
    :: FileIdentifier
    -> Cache
    -> Expr Src Import
    -> Text
    -> Maybe (Maybe Src, Expr Src Void)
    -> Expr Src Void
    -> TypeCheck.TypingContext Src
    -> IO (Either (TypeCheck.TypeError Src Void) (TypeCheck.TypingContext Src))
extendTopLevelLet fileId cache parsedValue name annotation value accCtx = do
    inferred <- inferBinding
    pure do
        (typ, normal) <- inferred
        forM_ annotation \(_, expected) ->
            TypeCheck.checkLetAnnotation expected value typ accCtx
        return (TypeCheck.extendAlreadyChecked name typ normal accCtx)
  where
    -- The type of the value, and an expression to bind the name to.  The
    -- shortcuts here check the value alone, so the annotation is checked
    -- against the result above.
    inferBinding =
        case singleCodeImport parsedValue >>= lookupCachedImport fileId cache of
            Just known ->
                pure (Right known)
            Nothing -> do
                -- Type-check the resolved value.  Checking the detached parsed
                -- right-hand side would look up @?@ arms by a path that starts
                -- again at the fragment, and can pick an arm from elsewhere
                -- in the file.
                let checked = TypeCheck.typeWithContext accCtx value
                pure (fmap (\typ -> (Core.denote typ, Core.denote value)) checked)

-- | Semantic diagnostics that survive a later parse error: their source
--   slice is unchanged in the new text and ends before the parse error
--   starts.
survivingErrors
    :: Text                      -- ^ current text
    -> DocErrors                 -- ^ errors of the previous analysis
    -> (Int, Int)                -- ^ where the parse error starts
    -> ([Diagnostic], [DhallError])
survivingErrors txt previous parseStart =
    ( [ kept
      | kept@Diagnostic{ _range = range_ } <- errImports previous
      , keeps (utf16RangeToCharacter txt (rangeFromJSON range_))
      ]
    , [ err
      | err <- errTypes previous
      , Just range_ <- [errorRange err]
      , keeps (parserRangeToCharacter txt range_)
      ]
    )
  where
    keeps range_@(Range _ right) =
        right <= parseStart
            && sliceInRange (errSemanticText previous) range_ == sliceInRange txt range_

-- | The range of the first diagnosis of an error, if it has one.
errorRange :: DhallError -> Maybe Range
errorRange err =
    case diagnose Nothing err of
        Diagnosis _ range_ _ : _ -> range_
        [] -> Nothing

-- | What analysing one version of a document found, not yet published.
data Analysis = Analysis
    { analysisErrors :: DocErrors
    , analysisCache :: Maybe Cache
    , analysisSources :: Map.Map Import.Chained Import.ResolvedImportSource
    , analysisSnap :: DocSnap -> DocSnap
    -- ^ What later requests can reuse from this analysis
    }

-- | Analyse one version of a document.  The results are published and kept
--   only if no later analysis of the document has started by the time they
--   are ready.
diagnoseDocument :: EvaluateSettings -> Uri -> DocSnap -> HandlerM ()
diagnoseDocument settings _uri started = do
  let txt = snapText started
  fileIdentifier <- fileIdentifierFromUri _uri
  -- make sure we don't keep a stale version around
  modifySharedCache (invalidateShared fileIdentifier)
  case uriToFilePath _uri of
      Just path ->
          invalidateImportPath path
      Nothing ->
          return ()
  checkout <- checkoutImportCache

  errorsRef <- use errors
  previousErrors <- liftIO $ Map.lookup _uri <$> IORef.readIORef errorsRef

  parsedDocument <- parseDoc txt
  Analysis{..} <- case parsedDocument of
      Left err -> do
          let parseStart =
                  parserPositionToCharacter txt $
                    case [ left | Diagnosis _ (Just (Range left _)) _ <- diagnose Nothing err ] of
                      [] -> (0, 0)
                      starts -> minimum starts
              (keptImports, keptTypes) =
                  case previousErrors of
                      Nothing -> ([], [])
                      Just previous -> survivingErrors txt previous parseStart
              previousText =
                  maybe txt errSemanticText previousErrors
          return Analysis
              { analysisErrors = DocErrors [err] keptImports keptTypes previousText
              , analysisCache = Nothing
              , analysisSources = Map.empty
              , analysisSnap = \snap -> snap { snapDependenciesUnknown = False }
              }
      Right parsed -> do
          negative <- use negativeImports
          remoteImportMode <- remoteImportModeFromConfig
          settings' <- settingsWithLogging settings
          logWithSettings settings' Dhall.LogImport ("Resolving imports for " <> getUri _uri)
          loaded <- liftIO $ loadCollected settings' remoteImportMode fileIdentifier parsed (checkoutCache checkout) negative
          case loaded of
            Left err ->
              -- Which files the failure came from is not known, so the
              -- dependencies stay unknown and any saved file rechecks this one.
              return Analysis
                  { analysisErrors = DocErrors [] [] [err] txt
                  , analysisCache = Nothing
                  , analysisSources = Map.empty
                  , analysisSnap = \snap -> snap { snapLastGood = Just txt }
                  }
            Right (cache', resolved, collected, sources) -> do
              logWithSettings settings' Dhall.LogTypecheck ("Typechecking " <> getUri _uri)
              (typeErrs, prefix) <-
                  liftIO $
                      typecheckCollected
                          collected
                          resolved
                          parsed
                          (snapPrefix started)
                          fileIdentifier
                          cache'
              importDiagnostics <- liftIO $
                  mapM (collectedDiagnostic _uri txt fileIdentifier cache' parsed sources) collected
              dependencies <- liftIO $ localDependencies fileIdentifier cache' collected
              let document =
                      PartialDocument resolved (fillImportHoles collected resolved)
              return Analysis
                  { analysisErrors = DocErrors [] importDiagnostics typeErrs txt
                  , analysisCache = Just cache'
                  , analysisSources = sources
                  , analysisSnap = \snap -> snap
                      { snapLastGood = Just txt
                      , snapPrefix = prefix
                      , snapResolved = Just document
                      , snapDependencies = dependencies
                      , snapDependenciesUnknown = False
                      }
                  }

  let DocErrors{..} = analysisErrors
      suggestions =
        case parsedDocument of
          Right expr -> suggest txt expr
          _ -> []

      suggestionToDiagnostic Suggestion { range = range_, .. } =
        let _range = rangeToJSON (characterRangeToUtf16 txt range_)
            _severity = Just DiagnosticSeverity_Hint
            _source = Just "Dhall.Lint"
            _code = Nothing
            _codeDescription = Nothing
            _message = suggestion
            _tags =
                if "Unused let binding" `Text.isPrefixOf` suggestion
                    then Just [DiagnosticTag_Unnecessary]
                    else Nothing
            _relatedInformation = Nothing
            _data_ = Nothing
        in Diagnostic {..}

      diagnosisToDiagnostic Diagnosis { range = range_, .. } =
        let _range = case range_ of
              Just range' ->
                rangeToJSON
                  (characterRangeToUtf16 txt (parserRangeToCharacter txt range'))
              Nothing     -> LSP.Types.Range (Position 0 0) (Position 0 0)
            _severity = Just DiagnosticSeverity_Error
            _source = Just doctor
            _code = Nothing
            _codeDescription = Nothing
            _tags = Nothing
            _message = diagnosis
            _relatedInformation = Nothing
            _data_ = Nothing
        in Diagnostic {..}

  cfg <- liftLSP LSP.getConfig
  let cseOpts = cseOptionsFromServerConfig cfg
      _diagnostics =
              concatMap (map diagnosisToDiagnostic . diagnose cseOpts) errParse
              ++ errImports
              ++ concatMap (map diagnosisToDiagnostic . diagnose cseOpts) errTypes
              ++ map suggestionToDiagnostic suggestions

  env <- liftLSP LSP.getLspEnv
  sharedRef <- use importCache
  sourcesRef <- use importSources
  docs <- use documents
  liftIO $ commitAnalysis docs _uri started \snap -> do
      forM_ analysisCache \cache' ->
          IORef.atomicModifyIORef' sharedRef \shared ->
              (commitShared checkout cache' shared, ())
      IORef.atomicModifyIORef' sourcesRef \old ->
          (Map.union analysisSources old, ())
      IORef.atomicModifyIORef' errorsRef \errorMap ->
          ( if null errParse && null errImports && null errTypes
                then Map.delete _uri errorMap
                else Map.insert _uri analysisErrors errorMap
          , ()
          )
      let _version = snapVersion snap
      LSP.runLspT env $
          LSP.sendNotification SMethod_TextDocumentPublishDiagnostics PublishDiagnosticsParams{ _uri, _version, _diagnostics }
      return (analysisSnap snap)

documentFormattingHandler :: Handlers HandlerM
documentFormattingHandler =
    LSP.requestHandler SMethod_TextDocumentFormatting \request respond -> handleErrorWithDefault respond (InL []) do
        let _uri = request^.params.textDocument.uri

        txt <- readUri _uri

        headerAndExpr <- parseDocWithHeader txt
        (header, expr) <- case headerAndExpr of
          Right res -> return res
          _ -> throwE (Warning, "Failed to format dhall code; parse error.")

        ServerConfig{..} <- liftLSP LSP.getConfig

        let numLines = fromIntegral (Text.length txt)
        let _newText= formatExprWithHeader chosenCharacterSet expr header
        let _range = LSP.Types.Range (Position 0 0) (Position numLines 0)

        respond (Right (InL [TextEdit{..}]))


executeCommandHandler :: EvaluateSettings -> Handlers HandlerM
executeCommandHandler settings =
    LSP.requestHandler SMethod_WorkspaceExecuteCommand \request respond -> handleErrorWithDefault respond (InL Aeson.Null) do
        let command_ = request^.params.command
        if  | command_ == "dhall.server.lint" ->
                executeLintAndFormat request respond
            | command_ == "dhall.server.annotateLet" ->
                executeAnnotateLet settings request
            | command_ == "dhall.server.freezeImport" ->
                executeFreezeImport settings request
            | command_ == "dhall.server.freezeAllImports" ->
                executeFreezeAllImports settings request
            | command_ == "dhall.server.unfreezeImport" ->
                executeUnfreezeImport request
            | command_ == "dhall.server.unfreezeAllImports" ->
                executeUnfreezeAllImports request
            | command_ == "dhall.server.checkImportHash" ->
                executeCheckImportHash settings request
            | command_ == "dhall.server.explain" ->
                executeExplain request respond
            | command_ == "dhall.server.normalize" ->
                executeNormalize settings request respond
            | command_ == "dhall.server.showOriginalSource" ->
                executeShowOriginal settings request respond
            | otherwise -> do
                throwE
                    ( Warning
                    , "Command '" <> command_ <> "' not known; ignored."
                    )

getCommandArguments
    :: FromJSON a => TRequestMessage 'Method_WorkspaceExecuteCommand -> HandlerM a
-- (HasParams s a, FromJSON a) => s -> HandlerM a
getCommandArguments request = do
  json <- case request ^. params . arguments of
    Just (x : _) -> return x
    _ -> throwE (Error, "Failed to execute command; arguments missing.")
  case Aeson.fromJSON json of
    Aeson.Success args ->
        return args
    _ ->
        throwE (Error, "Failed to execute command; failed to parse arguments.")

-- implements dhall.server.lint
executeLintAndFormat
    :: TRequestMessage 'Method_WorkspaceExecuteCommand
    -> (Either a (Value |? Null) -> HandlerM b)
    -> HandlerM ()
executeLintAndFormat request respond = do
  uri_ <- getCommandArguments request
  txt <- readUri uri_

  headerAndExpr <- parseDocWithHeader txt
  (header, expr) <- case headerAndExpr of
    Right res -> return res
    _ -> throwE (Warning, "Failed to lint dhall code; parse error.")

  ServerConfig{..} <- liftLSP LSP.getConfig

  let numLines = fromIntegral (Text.length txt)

  let _newText = formatExprWithHeader chosenCharacterSet (lint expr) header

  let _range = LSP.Types.Range (Position 0 0) (Position numLines 0)

  let _edit =
          WorkspaceEdit
              { _changes = Just (Map.singleton uri_ [TextEdit{..}])
              , _documentChanges = Nothing
              , _changeAnnotations = Nothing
              }

  let _label = Nothing

  _ <- respond (Right (InL Aeson.Null))

  _ <- liftLSP (LSP.sendRequest SMethod_WorkspaceApplyEdit ApplyWorkspaceEditParams{ _label, _edit } nullHandler)

  return ()

executeAnnotateLet
    :: EvaluateSettings
    -> TRequestMessage 'Method_WorkspaceExecuteCommand
    -> HandlerM ()
executeAnnotateLet settings request = do
  args <- getCommandArguments request :: HandlerM TextDocumentPositionParams
  let uri_ = args ^. textDocument . uri

  txt <- readUri uri_
  let (line_, col_) =
        utf16PositionToCharacter
          txt
          ( fromIntegral (args ^. position . line)
          , fromIntegral (args ^. position . character)
          )
  -- The edit is placed by position, so it has to come from the current text.
  parsedCurrent <- parseDoc txt
  parsed <- case parsedCurrent of
    Right e -> return e
    Left _ -> throwE (Warning, "Failed to annotate let binding; did not parse.")
  document <-
      tryLoadForTyping settings uri_ parsed
          >>= maybe (throwE (Warning, "Failed to annotate let binding; not well-typed.")) return

  -- The type of a failed import's stand-in must not be written into the file.
  case bindingScope txt (line_, col_) (partialTree document) of
    Just (binders, Note _ (Core.Let Core.Binding{ Core.annotation = annotation, Core.value = value } _))
      | needsImport binders value || any (needsImport binders . snd) annotation ->
          throwE
            ( Warning
            , "Failed to annotate let binding; it depends on an import that did not resolve."
            )
    _ -> return ()

  ServerConfig { chosenCharacterSet } <- liftLSP LSP.getConfig

  (annotSrc, annotExpr)
    <- case annotateLetExpr txt (line_, col_) TypeCheck.emptyTypingContext (partialView document) of
      Right x -> return x
      Left msg -> throwE (Warning, Text.pack msg)

  let _range = rangeToJSON (characterRangeToUtf16 txt (exactRangeFromDhall txt annotSrc))

  -- The annotation Src starts right before the colon (or, for an
  -- unannotated let, is a zero-width span right before the @=@) and runs
  -- through the whitespace before @=@.  Replacing it with colon, type, and
  -- one trailing space keeps both sides spaced: @let a : Natural = 2@.
  let _newText =
          ": "
              <> formatExpr chosenCharacterSet annotExpr
              <> " "

  version <- documentVersion uri_
  current <- readUri uri_
  if current /= txt
      then throwE (Warning, "The document changed before the annotation could be applied.")
      else return ()
  let _edit = versionedEdit uri_ version _range _newText

  let _label = Nothing

  _ <- liftLSP (LSP.sendRequest SMethod_WorkspaceApplyEdit ApplyWorkspaceEditParams{ _label, _edit } nullHandler)

  return ()

executeFreezeAllImports
    :: EvaluateSettings
    -> TRequestMessage 'Method_WorkspaceExecuteCommand
    -> HandlerM ()
executeFreezeAllImports settings request = do
  uri_ <- getCommandArguments request

  fileIdentifier <- fileIdentifierFromUri uri_
  txt <- readUri uri_
  parsed <- parseDoc txt
  expr <- case parsed of
    Right e -> return e
    Left _ -> throwE (Warning, "Could not freeze imports; did not parse.")

  let importRanges = getAllImportsWithHashPositions txt expr
  remoteImportMode <- remoteImportModeFromConfig
  settings' <- settingsWithLogging settings
  edits_ <- forM importRanges $ \(import_, hashRange) -> do
    checkout <- checkoutImportCache
    let importExpr = Embed (stripHash import_)

    hashResult <- liftIO $ computeSemanticHash settings' remoteImportMode fileIdentifier importExpr (checkoutCache checkout)
    (cache', hash) <- case hashResult of
      Right (c, t) -> return (c, t)
      Left _ -> throwE (Error, "Could not freeze import; failed to evaluate import.")
    commitImportCache checkout cache'

    let Range (x1, y1) (x2, y2) = characterRangeToUtf16 txt hashRange
    let _range = LSP.Types.Range (Position (fromIntegral x1) (fromIntegral y1)) (Position (fromIntegral x2) (fromIntegral y2))
    let _newText = " " <> hash
    return TextEdit{..}

  let _edit = WorkspaceEdit
          { _changes = Just (Map.singleton uri_ edits_)
          , _documentChanges = Nothing
          , _changeAnnotations = Nothing
          }

  let _label = Nothing

  _ <- liftLSP (LSP.sendRequest SMethod_WorkspaceApplyEdit ApplyWorkspaceEditParams{ _edit, _label } nullHandler)

  return ()

-- | The import whose span contains the cursor, or a warning for the user.
--   Shared by the freeze, unfreeze, and check-hash commands.
importAtCursor :: Text -> Expr Src Import -> (Int, Int) -> HandlerM (Src, Import)
importAtCursor txt expr pos =
    case exprAt txt pos expr of
        Just (Note src (Embed i)) -> return (src, i)
        _ -> throwE (Warning, "You weren't pointing at an import!")

executeFreezeImport
    :: EvaluateSettings
    -> TRequestMessage 'Method_WorkspaceExecuteCommand
    -> HandlerM ()
executeFreezeImport settings request = do
  args <- getCommandArguments request :: HandlerM TextDocumentPositionParams
  let uri_  = args ^. textDocument . uri

  txt <- readUri uri_
  let (line_, col_) =
        utf16PositionToCharacter
          txt
          ( fromIntegral (args ^. position . line)
          , fromIntegral (args ^. position . character)
          )
  parsed <- parseDoc txt
  expr <- case parsed of
    Right e -> return e
    Left _ -> throwE (Warning, "Could not freeze import; did not parse.")

  (src, import_) <- importAtCursor txt expr (line_, col_)

  hashRange <- case getImportHashPosition txt src of
      Just range_ -> return range_
      Nothing -> throwE (Error, "Failed to re-parse import!")

  fileIdentifier <- fileIdentifierFromUri uri_
  checkout <- checkoutImportCache
  let importExpr = Embed (stripHash import_)

  remoteImportMode <- remoteImportModeFromConfig
  settings' <- settingsWithLogging settings
  hashResult <- liftIO $ computeSemanticHash settings' remoteImportMode fileIdentifier importExpr (checkoutCache checkout)
  (cache', hash) <- case hashResult of
    Right (c, t) -> return (c, t)
    Left _ -> throwE (Error, "Could not freeze import; failed to evaluate import.")
  commitImportCache checkout cache'

  let Range (x1, y1) (x2, y2) = characterRangeToUtf16 txt hashRange
  let _range = LSP.Types.Range (Position (fromIntegral x1) (fromIntegral y1)) (Position (fromIntegral x2) (fromIntegral y2))
  let _newText = " " <> hash

  let _edit = WorkspaceEdit
          { _changes = Just (Map.singleton uri_ [TextEdit{..}])
          , _documentChanges = Nothing
          , _changeAnnotations = Nothing
          }

  let _label = Nothing

  _ <- liftLSP (LSP.sendRequest SMethod_WorkspaceApplyEdit ApplyWorkspaceEditParams{ _edit, _label } nullHandler)

  return ()

-- | Normalize one hashed import and compare the result with its annotation.
executeCheckImportHash
    :: EvaluateSettings
    -> TRequestMessage 'Method_WorkspaceExecuteCommand
    -> HandlerM ()
executeCheckImportHash settings request = do
  args <- getCommandArguments request :: HandlerM TextDocumentPositionParams
  let uri_  = args ^. textDocument . uri

  txt <- readUri uri_
  let (line_, col_) =
        utf16PositionToCharacter
          txt
          ( fromIntegral (args ^. position . line)
          , fromIntegral (args ^. position . character)
          )
  parsed <- parseDoc txt
  expr <- case parsed of
    Right e -> return e
    Left _ -> throwE (Warning, "Could not check import hash; did not parse.")

  (_, import_) <- importAtCursor txt expr (line_, col_)

  digest <- case import_ of
    Import (ImportHashed (Just digest) _) _ ->
        return digest
    _ ->
        throwE (Info, "This import has no hash to check.")

  fileIdentifier <- fileIdentifierFromUri uri_
  checkout <- checkoutImportCache
  remoteImportMode <- remoteImportModeFromConfig
  settings' <- settingsWithLogging settings
  hashResult <-
    liftIO $ computeSemanticHash settings' remoteImportMode fileIdentifier (Embed (stripHash import_)) (checkoutCache checkout)
  (cache', actual) <- case hashResult of
    Right found -> return found
    Left _ -> throwE (Error, "Could not check import hash; failed to evaluate import.")
  commitImportCache checkout cache'

  let expected = "sha256:" <> Text.pack (show digest)
  if actual == expected
    then throwE (Info, "Import hash matches.")
    else throwE
        ( Error
        , "Import hash does not match.\nExpected "
            <> expected
            <> "\nActual "
            <> actual
        )

-- | Delete one import hash.  A @missing@ import is left alone: without the
--   hash it does not resolve.
executeUnfreezeImport
    :: TRequestMessage 'Method_WorkspaceExecuteCommand
    -> HandlerM ()
executeUnfreezeImport request = do
  args <- getCommandArguments request :: HandlerM TextDocumentPositionParams
  let uri_  = args ^. textDocument . uri

  txt <- readUri uri_
  let (line_, col_) =
        utf16PositionToCharacter
          txt
          ( fromIntegral (args ^. position . line)
          , fromIntegral (args ^. position . character)
          )
  parsed <- parseDoc txt
  expr <- case parsed of
    Right e -> return e
    Left _ -> throwE (Warning, "Could not unfreeze import; did not parse.")

  (src, import_) <- importAtCursor txt expr (line_, col_)

  case import_ of
    Import (ImportHashed _ Missing) _ ->
      throwE (Warning, "A missing import is left unchanged, because without its hash it always fails.")
    _ -> return ()

  hashRange <- case getImportHashPosition txt src of
      Just range_ -> return range_
      Nothing -> throwE (Error, "Failed to re-parse import!")

  let Range (x1, y1) (x2, y2) = characterRangeToUtf16 txt hashRange
  let _range = LSP.Types.Range (Position (fromIntegral x1) (fromIntegral y1)) (Position (fromIntegral x2) (fromIntegral y2))
      _newText = ""
      _edit = WorkspaceEdit
          { _changes = Just (Map.singleton uri_ [TextEdit{..}])
          , _documentChanges = Nothing
          , _changeAnnotations = Nothing
          }
      _label = Nothing

  _ <- liftLSP (LSP.sendRequest SMethod_WorkspaceApplyEdit ApplyWorkspaceEditParams{ _edit, _label } nullHandler)
  return ()

executeUnfreezeAllImports
    :: TRequestMessage 'Method_WorkspaceExecuteCommand
    -> HandlerM ()
executeUnfreezeAllImports request = do
  uri_ <- getCommandArguments request
  txt <- readUri uri_
  parsed <- parseDoc txt
  expr <- case parsed of
    Right e -> return e
    Left _ -> throwE (Warning, "Could not unfreeze imports; did not parse.")

  let edits_ =
        [ TextEdit
            { _range = LSP.Types.Range
                (Position (fromIntegral x1) (fromIntegral y1))
                (Position (fromIntegral x2) (fromIntegral y2))
            , _newText = ""
            }
        | (import_, hashRange) <- getAllImportsWithHashPositions txt expr
        , case import_ of
            Import (ImportHashed _ Missing) _ -> False
            _ -> True
        , let Range (x1, y1) (x2, y2) = characterRangeToUtf16 txt hashRange
        ]
      _edit = WorkspaceEdit
          { _changes = Just (Map.singleton uri_ edits_)
          , _documentChanges = Nothing
          , _changeAnnotations = Nothing
          }
      _label = Nothing

  _ <- liftLSP (LSP.sendRequest SMethod_WorkspaceApplyEdit ApplyWorkspaceEditParams{ _edit, _label } nullHandler)
  return ()

-- | Complete a record or union that is not a plain dotted name, such as
--   `(f x).` or `{ a = 1 }.`.  The completion target is the balanced
--   expression before the dot, typechecked in the context of the binders
--   leading up to it, so the surrounding code does not have to parse.
completeBeforeDot
    :: EvaluateSettings
    -> Uri
    -> Text
    -> (Int, Int)
    -> HandlerM [Completion]
completeBeforeDot settings uri_ txt (line_, col_) = do
    let off = positionToOffset txt (line_, col_)
        before = Text.take off txt
        (lead, typed) = Text.breakOnEnd "." before
        baseCol = col_ - fromIntegral (Text.length typed) - 1
    if Text.null lead || Text.any (== '\n') typed || baseCol < 0
        then return []
        else do
            let beforeDot = Text.dropEnd (Text.length typed + 1) before
            case expressionBefore beforeDot of
                Nothing ->
                    return []
                Just (start, targetText) -> do
                    fileIdentifier <- fileIdentifierFromUri uri_
                    checkout <- checkoutImportCache
                    remoteImportMode <- remoteImportModeFromConfig
                    settings' <- settingsWithLogging settings
                    let bindersExpr = binderExprFromText (Text.take start beforeDot)
                    loadedBinders <- liftIO $ load settings' remoteImportMode fileIdentifier bindersExpr (checkoutCache checkout)
                    case loadedBinders of
                        Left _ ->
                            return []
                        Right (cache', bindersExpr') -> do
                            parsedTarget <- parseDoc targetText
                            case parsedTarget of
                                Left _ ->
                                    return []
                                Right targetExpr -> do
                                    loaded <- liftIO $ load settings' remoteImportMode fileIdentifier targetExpr cache'
                                    case loaded of
                                        Left _ ->
                                            return []
                                        Right (cache'', targetExpr') -> do
                                            commitImportCache checkout cache''
                                            return $
                                                completeProjections
                                                    (buildCompletionContext bindersExpr')
                                                    targetExpr'

completionHandler :: EvaluateSettings -> Handlers HandlerM
completionHandler settings =
  LSP.requestHandler SMethod_TextDocumentCompletion \request respond -> handleErrorWithDefault respond (InR (InL (CompletionList False Nothing []))) do
    let uri_  = request ^. params . textDocument . uri

    txt <- readUri uri_
    let (line_, col_) =
            utf16PositionToCharacter
                txt
                ( fromIntegral (request ^. params . position . line)
                , fromIntegral (request ^. params . position . character)
                )
    remoteImportMode <- remoteImportModeFromConfig
    settings' <- settingsWithLogging settings
    let (completionLeadup, completionPrefix) = completionQueryAt txt (line_, col_)

    let computeCompletions
          -- environment variable
          | "env:" `isPrefixOf` completionPrefix =
            liftIO completeEnvironmentImport

          -- local import
          | any (`isPrefixOf` completionPrefix) [ "/", "./", "../", "~/" ] = do
            let relativeTo | Just path <- uriToFilePath uri_ = path
                         | otherwise = "."
            liftIO $ completeLocalImport relativeTo (Text.unpack completionPrefix)

          -- record projection / union constructor
          | (target_, _) <- Text.breakOnEnd "." completionPrefix
          , not (Text.null target_) = do
            let bindersExpr = binderExprFromText completionLeadup

            fileIdentifier <- fileIdentifierFromUri uri_
            checkout <- checkoutImportCache
            loadedBinders <- liftIO $ load settings' remoteImportMode fileIdentifier bindersExpr (checkoutCache checkout)

            (cache', bindersExpr') <-
              case loadedBinders of
                Right (cache', binders) ->
                  return (cache', binders)
                Left _ -> throwE (Log, "Could not complete projection; failed to load binders expression.")

            let completionContext = buildCompletionContext bindersExpr'

            parsedTarget <- parseDoc (Text.dropEnd 1 target_)
            case parsedTarget of
              Left _ ->
                  return []
              Right targetExpr -> do
                loaded' <- liftIO $ load settings' remoteImportMode fileIdentifier targetExpr cache'
                case loaded' of
                  Right (cache'', targetExpr') -> do
                    commitImportCache checkout cache''
                    return (completeProjections completionContext targetExpr')
                  Left _ -> return []

          -- complete identifiers in scope
          | otherwise = do
            let bindersExpr = binderExprFromText completionLeadup

            fileIdentifier <- fileIdentifierFromUri uri_
            checkout <- checkoutImportCache
            loadedBinders <- liftIO $ load settings' remoteImportMode fileIdentifier bindersExpr (checkoutCache checkout)

            bindersExpr' <-
              case loadedBinders of
                Right (cache', binders) -> do
                  commitImportCache checkout cache'
                  return binders
                Left _ -> throwE (Log, "Could not complete projection; failed to load binders expression.")

            let context_ = buildCompletionContext bindersExpr'
                banned = namesBeingDefined bindersExpr

            return
                [ item
                | item <- completeFromContext context_
                , completeText item `notElem` banned
                ]

    dotted <- computeCompletions
    typed <-
        if null dotted
            then completeBeforeDot settings uri_ txt (line_, col_)
            else return []
    let completions = dotted ++ typed

    cfg@ServerConfig { maxOutputSize } <- liftLSP LSP.getConfig
    let cseOpts = cseOptionsFromServerConfig cfg

    let toCompletionItem (Completion {..}) = CompletionItem {..}
         where
          _label = completeText
          _labelDetails = Nothing
          _kind = Nothing
          _tags = mempty
          _detail = fmap (completionDetail maxOutputSize cseOpts) completeType
          _documentation = Nothing
          _deprecated = Nothing
          _preselect = Nothing
          _sortText = Nothing
          _filterText = Nothing
          _insertText = Nothing
          _insertTextFormat = Nothing
          _insertTextMode = Nothing
          _textEdit = Nothing
          _textEditText = Nothing
          _additionalTextEdits = Nothing
          _commitCharacters = Nothing
          _command = Nothing
          _data_ = Nothing

    let _items = (map toCompletionItem completions)
    let _itemDefaults = Nothing
    let _isIncomplete = False

    respond (Right (InR (InL CompletionList{..})))

nullHandler :: a -> LspT ServerConfig IO ()
nullHandler _ = return ()

-- implements dhall.server.explain
--
-- The first argument is the document URI.  An optional second argument is
-- the range of the diagnostic the client wants explained; without it the
-- first explainable error is used.
executeExplain
    :: TRequestMessage 'Method_WorkspaceExecuteCommand
    -> (Either a (Value |? Null) -> HandlerM b)
    -> HandlerM ()
executeExplain request respond = do
    (uri_, wantedRange) <- case request ^. params . arguments of
        Just [u] ->
            case Aeson.fromJSON u of
                Aeson.Success uri_ ->
                    return (uri_, Nothing)
                _ ->
                    throwE (Error, "Failed to execute command; failed to parse arguments.")
        Just [u, r] ->
            case (Aeson.fromJSON u, Aeson.fromJSON r) of
                (Aeson.Success uri_, Aeson.Success range_) ->
                    return (uri_, Just range_)
                _ ->
                    throwE (Error, "Failed to execute command; failed to parse arguments.")
        _ ->
            throwE (Error, "Failed to execute command; arguments missing.")
    cfg@ServerConfig { maxOutputSize } <- liftLSP LSP.getConfig
    let cseOpts = cseOptionsFromServerConfig cfg
    errorsRef <- use errors
    errorMap <- liftIO (IORef.readIORef errorsRef)
    explanations <- case Map.lookup uri_ errorMap of
        Nothing ->
            throwE (Info, "There is no error to explain in this file.")
        Just docErrors ->
            return
                [ diagnosis_
                | err <- errParse docErrors ++ errTypes docErrors
                , Just diagnosis_ <- [explain cseOpts maxOutputSize err]
                ]
    txt <- readUri uri_
    let overlaps wanted (Diagnosis _ (Just range_) _) =
            rangesOverlap
                (utf16RangeToCharacter txt (rangeFromJSON wanted))
                (parserRangeToCharacter txt range_)
        overlaps _ _ =
            False
        chosen = case wantedRange of
            Just wanted ->
                case filter (overlaps wanted) explanations of
                    (diagnosis_ : _) -> Just diagnosis_
                    [] -> listToMaybe explanations
            Nothing ->
                listToMaybe explanations
    explanation <- case chosen of
        Just diagnosis_ -> return diagnosis_
        Nothing -> throwE (Info, "There is no error to explain in this file.")
    -- The VS Code client on the winitzki-vscode-dhall-lsp-server branch
    -- serves `dhall-explain:?…` from memory via ExplainProvider.
    let body = diagnosis explanation
        _uri = Uri ("dhall-explain:?" <> Text.pack (URIEncode.encode (Text.unpack body)))
        _external = Just False
        _takeFocus = Just True
        _selection = Nothing
    _ <- respond (Right (InL Aeson.Null))
    _ <- liftLSP $
            LSP.sendRequest
                SMethod_WindowShowDocument
                ShowDocumentParams { _uri, _external, _takeFocus, _selection }
                nullHandler
    return ()

executeNormalize
    :: EvaluateSettings
    -> TRequestMessage 'Method_WorkspaceExecuteCommand
    -> (Either a (Value |? Null) -> HandlerM b)
    -> HandlerM ()
executeNormalize settings request respond = do
    (uri_, range_, givenBytes) <- case request ^. params . arguments of
        Just [u, r] ->
            case (Aeson.fromJSON u, Aeson.fromJSON r) of
                (Aeson.Success uri_, Aeson.Success range_) ->
                    return (uri_, range_, Nothing)
                _ -> throwE (Error, "Could not parse normalize arguments.")
        Just [u, r, n] ->
            case (Aeson.fromJSON u, Aeson.fromJSON r, Aeson.fromJSON n) of
                (Aeson.Success uri_, Aeson.Success range_, Aeson.Success bytes) ->
                    return (uri_, range_, Just bytes)
                _ -> throwE (Error, "Could not parse normalize arguments.")
        _ -> throwE (Error, "Normalize selection is missing arguments.")
    txt <- readUri uri_
    let selected = textInRange txt range_
    if Text.null (Text.strip selected)
        then throwE (Info, "The selection is empty, so there is nothing to normalize.")
        else return ()
    parsedSelection <- parseDoc selected
    expr <- case parsedSelection of
        Right e -> return e
        Left err ->
            throwE
                ( Warning
                , "The selection was not normalized because it does not parse:\n"
                    <> parseErrorText err
                )
    cfg@ServerConfig { maxOutputSize, chosenCharacterSet } <- liftLSP LSP.getConfig
    let cseOpts = cseOptionsFromServerConfig cfg
    let bytes = fromMaybe maxOutputSize givenBytes
        -- Same safety limits the editor used before the output cap became
        -- optional: 256MiB of allocation and 30 seconds.
        allocationBytes = 256 * 1024 * 1024 :: Int64
        timeoutMicros = 30 * 1000 * 1000
        -- CSE shrinks the text after quoting, so the quote budget would
        -- refuse a normal form that the final document still fits.
        quoteBudget = case cseOpts of
            Just _ ->
                Nothing
            Nothing ->
                Just bytes
    settings' <- settingsWithLogging settings
    -- Normalizing with the enclosing let bindings uses the current
    -- buffer even when the file does not type-check as a whole.
    -- With a syntax error the bindings come from the last text that parsed,
    -- which is only safe when nothing up to the selection has changed since.
    let LSP.Types.Range (Position startLine startColumn) (Position endLine endColumn) = range_
        start = utf16PositionToCharacter txt (fromIntegral startLine, fromIntegral startColumn)
        end = utf16PositionToCharacter txt (fromIntegral endLine, fromIntegral endColumn)
        upToSelection =
            Text.take (positionToOffset txt end)
    docs <- use documents
    snap <- liftIO (lookupDocument docs uri_)
    parsedCurrent <- parseDoc txt
    let bindingsUsable = case parsedCurrent of
            Right _ -> True
            Left _ ->
                maybe False ((== upToSelection txt) . upToSelection) (snap >>= snapLastGood)
    document <-
        if bindingsUsable
            then catchE (loadForTyping settings uri_) (\_ -> return Nothing)
            else return Nothing
    -- A failed import only has a made-up stand-in value, which must not end
    -- up in the file.
    case document >>= selectionScope txt start selected . partialTree of
        Just (binders, found)
            | needsImport binders found ->
                throwE
                    ( Warning
                    , "The selection was not normalized because it depends on an import that did not resolve."
                    )
        _ -> return ()
    let scoped = do
            view <- partialView <$> document
            (binders, found) <- selectionScope txt start selected view
            guard (not (needsUnavailable binders found))
            context <- contextOf binders
            return (context, found)
        selectionHasImport =
            case parsedSelection of
                Right selectedExpr ->
                    not (null [ () | Core.Embed _ <- universeOf Core.subExpressions selectedExpr ])
                        || any isAlt (universeOf Core.subExpressions selectedExpr)
                Left _ ->
                    False
        isAlt Core.ImportAlt{} = True
        isAlt _ = False
    -- A missing partial document means the imports were not resolved.  The
    -- fallback path would otherwise normalize the raw selection, including
    -- an import, even when the buffer still parses.  A syntax error still
    -- refuses an import in the selection, even if the last good parse loaded.
    case (parsedCurrent, document, selectionHasImport) of
        (Left _, _, True) ->
            throwE
                ( Warning
                , "The selection was not normalized because it contains an import that was not resolved."
                )
        (_, Nothing, True) ->
            throwE
                ( Warning
                , "The selection was not normalized because it contains an import that was not resolved."
                )
        _ ->
            return ()
    logWithSettings settings' Dhall.LogNF ("Normalizing selection in " <> getUri uri_)
    let rendered QuotedCut =
            Nothing
        rendered (QuotedComplete nf) =
            let charSet =
                    Pretty.chooseCharsetOrUseDefault
                        (Pretty.detectCharacterSet nf)
                        chosenCharacterSet
                doc =
                    Pretty.prettyCharacterSet charSet displayed
                displayed = Core.prettyWithCSEUsing charSet cseOpts nf
                isLet = case Core.shallowDenote displayed of
                    Core.Let _ _ -> True
                    _ -> False
            in case Bounded.prettyBounded bytes doc of
                Bounded.Truncated _ ->
                    Nothing
                Bounded.Complete text ->
                    Just (isLet, text)
        runNormalize normalize =
            Bounded.runLimited
                (Just allocationBytes)
                (Just timeoutMicros)
                (do quoted <- normalize
                    evaluate (force (rendered quoted)))
    -- Finding the scoped selection happens first.  Normalization, CSE, and
    -- rendering run inside the timer for both CSE-on and CSE-off.
    outcome <- liftIO $ case scoped of
        Just (ctx, found) ->
            runNormalize (return (normalizeScoped quoteBudget ctx found))
        Nothing ->
            runNormalize (Bounded.normalizeCapped quoteBudget expr)
    case outcome of
        Left _ ->
            throwE (Warning, "Evaluation limit exceeded; the edit was refused.")
        Right Nothing ->
            throwE (Warning, "Normal form exceeded maxOutputSize; the edit was refused.")
        Right (Just (isLet, renderedText)) -> do
            -- CSE can introduce a top-level @let@, which is not valid in
            -- every splice context.  Parenthesize when needed and reparse
            -- the surrounding document before applying the edit.
            _newText <- adaptNormalizedEdit txt range_ bytes isLet renderedText
            version <- documentVersion uri_
            latest <- readUri uri_
            if latest /= txt
                then throwE (Warning, "The document changed before the selection could be normalized.")
                else return ()
            let _range = range_
                _edit = versionedEdit uri_ version _range _newText
                _label = Nothing
            _ <- respond (Right (InL Aeson.Null))
            _ <- liftLSP $
                    LSP.sendRequest
                        SMethod_WorkspaceApplyEdit
                        ApplyWorkspaceEditParams { _label, _edit }
                        nullHandler
            return ()

-- | Preserve the replacement's scope and check the surrounding parse.
adaptNormalizedEdit
    :: Text
    -> LSP.Types.Range
    -> Int
    -> Bool
    -> Text
    -> HandlerM Text
adaptNormalizedEdit original range_ maxBytes isLet renderedText = do
    originalParsed <- parseDoc original
    let -- A CSE @let@ is parenthesized even when the unparenthesized splice
        -- still parses: otherwise the generated binding can capture a name
        -- to the right of the selection.
        wrapped = "(" <> renderedText <> ")"
        preferred = if isLet then wrapped else renderedText
        tryCandidate candidate = parseDoc (replaceRange original range_ candidate)
        fits candidate =
            Bounded.utf8Bytes candidate <= maxBytes
        refuseTooLarge =
            throwE (Warning, "Normal form exceeded maxOutputSize; the edit was refused.")
        refuseParse =
            throwE
                ( Warning
                , "The normalized selection would not parse in context; the edit was refused."
                )
    chosen <- case originalParsed of
        -- A buffer that already fails to parse cannot be used to judge the
        -- splice.  Parenthesize a @let@ anyway so the replacement stays
        -- capture-safe if the surrounding text is repaired later.
        Left _ ->
            return preferred
        Right _ -> do
            parsed <- tryCandidate preferred
            case parsed of
                Right _ -> return preferred
                Left _ | isLet -> refuseParse
                Left _ -> do
                    wrappedParsed <- tryCandidate wrapped
                    case wrappedParsed of
                        Right _ -> return wrapped
                        Left _ -> refuseParse
    if fits chosen
        then return chosen
        else refuseTooLarge

replaceRange :: Text -> LSP.Types.Range -> Text -> Text
replaceRange source range_ replacement =
    Text.take from source <> replacement <> Text.drop to source
  where
    Range start end = utf16RangeToCharacter source (rangeFromJSON range_)
    from = positionToOffset source start
    to = positionToOffset source end

executeShowOriginal
    :: EvaluateSettings
    -> TRequestMessage 'Method_WorkspaceExecuteCommand
    -> (Either a (Value |? Null) -> HandlerM b)
    -> HandlerM ()
executeShowOriginal settings request respond = do
    uri_ <- getCommandArguments request :: HandlerM Uri
    -- A second argument, if given, is the position of the import to show.
    position_ <- case request ^. params . arguments of
        Just (_ : json : _) -> case Aeson.fromJSON json of
            Aeson.Success (Position line_ col) ->
                return (Just (fromIntegral line_, fromIntegral col))
            Aeson.Error _ ->
                throwE (Error, "Could not parse the position argument.")
        _ -> return Nothing
    txt <- readUri uri_
    parsed <- parseDoc txt
    parsedExpr <- case parsed of
        Right e -> return e
        Left _ -> throwE (Warning, "Could not parse this file.")
    candidates <- case position_ of
        Just pos -> do
            (_, imp) <- importAtCursor txt parsedExpr (utf16PositionToCharacter txt pos)
            return [imp]
        Nothing ->
            return [ imp | Core.Embed imp <- universeOf Core.subExpressions parsedExpr ]
    (imp, digest) <-
        case [ (imp, digest) | imp@(Import (ImportHashed (Just digest) _) _) <- candidates ] of
            found : _ -> return found
            [] -> throwE (Info, "There is no hashed import to show.")

    negative <- use negativeImports
    fileIdentifier <- fileIdentifierFromUri uri_
    remoteImportMode <- remoteImportModeFromConfig
    settings' <- settingsWithLogging settings
    -- Without its hash the import is fetched instead of being answered from
    -- the semantic cache.
    let plain = Core.Embed (stripHash imp)
        expected = "sha256:" <> Text.pack (show digest)
    loaded <- liftIO $
        loadCollected settings' remoteImportMode fileIdentifier plain emptyCache negative
    let fetched = do
            (cache', _, _, sources) <- either (const Nothing) Just loaded
            let identity = childImport fileIdentifier cache' (stripHash imp)
            source <- Map.lookup identity sources
            text <- Import.resolvedSourceText source
            return (cache', text)

    body <- case fetched of
        Just (cache', text) -> do
            actual <- liftIO $
                computeSemanticHash settings' remoteImportMode fileIdentifier plain cache'
            let label
                    | Right (_, found) <- actual, found == expected =
                        "-- Original source, verified: it matches " <> expected
                    | Right _ <- actual =
                        "-- Source as fetched now, which does NOT match " <> expected
                    | otherwise =
                        "-- Source as fetched now.  The hash could not be checked."
            return (label <> "\n" <> text)
        Nothing -> do
            decoded <- liftIO (Import.decodeSemanticCache digest)
            cfg@ServerConfig { maxOutputSize } <- liftLSP LSP.getConfig
            return $ case decoded of
                Nothing ->
                    "-- The original source could not be fetched, and the semantic cache has no entry for "
                        <> expected <> "\n"
                Just expr ->
                    "-- Decoded semantic-cache entry for " <> expected
                        <> ".  This is not the original source, which could not be fetched.\n"
                        <> renderDecoded maxOutputSize (cseOptionsFromServerConfig cfg) expr

    dir <- liftIO (getXdgDirectory XdgCache ("dhall-lsp" </> "sources"))
    liftIO (createDirectoryIfMissing True dir)
    let identity = childImport fileIdentifier emptyCache imp
        path = dir </> "original-" <> fileName (pretty (Import.chainedImport identity))
    liftIO (Text.IO.writeFile path body)
    let _uri = filePathToUri path
        _external = Just False
        _takeFocus = Just True
        _selection = Nothing
    _ <- respond (Right (InL Aeson.Null))
    _ <- liftLSP $
            LSP.sendRequest
                SMethod_WindowShowDocument
                ShowDocumentParams { _uri, _external, _takeFocus, _selection }
                nullHandler
    return ()

textInRange :: Text -> LSP.Types.Range -> Text
textInRange txt range_ =
    Text.take (max 0 (to - from)) (Text.drop from txt)
  where
    Range start end = utf16RangeToCharacter txt (rangeFromJSON range_)
    from = positionToOffset txt start
    to = positionToOffset txt end

parseErrorText :: DhallError -> Text
parseErrorText err =
    Text.intercalate "\n" [ message | Diagnosis { diagnosis = message } <- diagnose Nothing err ]

didOpenTextDocumentNotificationHandler :: EvaluateSettings -> Handlers HandlerM
didOpenTextDocumentNotificationHandler settings =
    LSP.notificationHandler SMethod_TextDocumentDidOpen \notification -> do
        let _uri = notification^.params.textDocument.uri
        diagnosticsHandler settings _uri

didSaveTextDocumentNotificationHandler :: EvaluateSettings -> Handlers HandlerM
didSaveTextDocumentNotificationHandler settings =
    LSP.notificationHandler SMethod_TextDocumentDidSave \notification -> do
        let _uri = notification^.params.textDocument.uri
        diagnosticsHandler settings _uri
        filesChanged settings [_uri]


-- this handler is a stab to prevent `lsp:no handler for:` messages.
initializedHandler :: Handlers HandlerM
initializedHandler =
    LSP.notificationHandler SMethod_Initialized \_ ->
        liftLSP (sendLogMessage "Dhall LSP Server initialized")

-- | The client tells us its trace level here; there is nothing to adjust.
--   This handler is a stub to prevent `lsp:no handler for:` messages.
setTraceHandler :: Handlers HandlerM
setTraceHandler =
    LSP.notificationHandler SMethod_SetTrace \_ -> return ()

-- this handler is a stab to prevent `lsp:no handler for:` messages.
workspaceChangeConfigurationHandler :: Handlers HandlerM
workspaceChangeConfigurationHandler =
    LSP.notificationHandler SMethod_WorkspaceDidChangeConfiguration \_ -> return ()

-- | Re-analyse after a short pause so typing does not block other requests.
textDocumentChangeHandler :: EvaluateSettings -> Handlers HandlerM
textDocumentChangeHandler settings =
    LSP.notificationHandler SMethod_TextDocumentDidChange \notification -> do
        let _uri = notification ^. params . textDocument . uri
        -- Numbered here, on the main thread, so that analyses are ordered as
        -- the edits were.
        started <- startAnalysis _uri
        forM_ started \analysis -> do
            docs <- use documents
            envRef <- use lspEnv
            snapshot <- lift State.get
            liftIO $ void $ forkIO $ do
                threadDelay 300000
                still <- isCurrent docs _uri analysis
                when still $ do
                    menv <- IORef.readIORef envRef
                    case menv of
                        Nothing -> return ()
                        Just env -> do
                            outcome <- Exception.try $ LSP.runLspT env $
                                State.evalStateT
                                    (Except.runExceptT (diagnoseDocument settings _uri analysis))
                                    snapshot
                            case outcome of
                                Left ex ->
                                    hPutStrLn stderr
                                        ("Warning: background analysis failed: "
                                            <> Import.plainShowImportError ex)
                                Right _ ->
                                    return ()

-- this handler is a stab to prevent `lsp:no handler for:` messages.
cancelationHandler :: Handlers HandlerM
cancelationHandler =
    LSP.notificationHandler SMethod_CancelRequest \_ -> return ()

-- This handler is a stub to prevent `lsp:no handler for:` messages.
documentDidCloseHandler :: Handlers HandlerM
documentDidCloseHandler =
    LSP.notificationHandler SMethod_TextDocumentDidClose \notification -> do
        let _uri = notification ^. params . textDocument . uri
        docs <- use documents
        errorsRef <- use errors
        env <- liftLSP LSP.getLspEnv
        let _version = Nothing
            _diagnostics = []
        liftIO $ closeDocument docs _uri do
            IORef.atomicModifyIORef' errorsRef \errorMap ->
                (Map.delete _uri errorMap, ())
            LSP.runLspT env $
                LSP.sendNotification
                    SMethod_TextDocumentPublishDiagnostics
                    PublishDiagnosticsParams { _uri, _version, _diagnostics }

documentVersion :: Uri -> HandlerM (Maybe Int32)
documentVersion uri_ = do
    mFile <- liftLSP (LSP.getVirtualFile (LSP.Types.toNormalizedUri uri_))
    return (LSP.virtualFileVersion <$> mFile)

-- | An edit the client applies only if the document is still this version.
versionedEdit :: Uri -> Maybe Int32 -> LSP.Types.Range -> Text -> WorkspaceEdit
versionedEdit uri_ version range_ newText =
    WorkspaceEdit
        { _changes = Just (Map.singleton uri_ [TextEdit { _range = range_, _newText = newText }])
        , _documentChanges =
            Just
                [ InL
                    TextDocumentEdit
                        { _textDocument =
                            OptionalVersionedTextDocumentIdentifier
                                { _uri = uri_
                                , _version = maybe (InR LSP.Types.Null) (InL . fromIntegral) version
                                }
                        , _edits = [InL TextEdit { _range = range_, _newText = newText }]
                        }
                ]
        , _changeAnnotations = Nothing
        }

handleErrorWithDefault :: (Either a1 b -> HandlerM a2)
 -> b
 -> HandlerM a2
 -> HandlerM a2
handleErrorWithDefault respond _default action =
    MC.catch (catchE action handler) ioHandler
  where
    -- An unexpected exception must not kill the server: log it and answer
    -- the pending request with the default value.
    ioHandler ex
        | Just async <- fromException ex =
            MC.throwM (async :: SomeAsyncException)
        | otherwise = do
            let _type_ = MessageType_Error
                _message =
                    "Internal error while processing the request: "
                        <> Text.pack (Import.plainShowImportError ex)
            liftLSP $ LSP.sendNotification SMethod_WindowLogMessage LogMessageParams{..}
            respond (Right _default)

    handler (Log, _message)  = do
                    let _type_ = MessageType_Log
                    liftLSP $ LSP.sendNotification SMethod_WindowLogMessage LogMessageParams{..}
                    respond (Right _default)

    handler (severity_, _message) = do
                    let _type_ = case severity_ of
                          Error   -> MessageType_Error
                          Warning -> MessageType_Warning
                          Info    -> MessageType_Info
#if !MIN_TOOL_VERSION_ghc(9,2,0)
                          Log     -> MessageType_Log
#endif

                    liftLSP $ LSP.sendNotification SMethod_WindowShowMessage ShowMessageParams{..}
                    respond (Right _default)
