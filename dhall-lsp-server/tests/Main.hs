{-# LANGUAGE CPP                   #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE ExplicitNamespaces    #-}
{-# LANGUAGE OverloadedLabels      #-}
{-# LANGUAGE OverloadedStrings     #-}

{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}

import Control.Applicative ((<|>))
import Control.Applicative.Combinators (skipManyTill)
import Control.Exception           (SomeException, bracket, bracket_, try)
import Control.Lens                ((^.), set)
import Control.Monad               (forM_)
import Control.Monad.IO.Class      (liftIO)
import Data.Void                   (Void)
import Data.IORef                  (atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.Int                    (Int32)
import Data.List                   (sort)
import qualified Data.Set          as Set
import Data.Maybe                  (fromJust, isJust)
import Data.Time.Clock             (diffUTCTime, getCurrentTime)
import Language.LSP.Protocol.Types
    ( ClientCapabilities
    , CodeAction (..)
    , CodeActionContext (..)
    , CodeActionKind (..)
    , CodeActionParams (..)
    , Command (..)
    , CompletionItem (..)
    , Diagnostic (..)
    , DiagnosticRelatedInformation (DiagnosticRelatedInformation)
    , DidSaveTextDocumentParams (..)
    , PublishDiagnosticsParams (..)
    , RenameParams (..)
    , ShowDocumentParams (..)
    , uriToFilePath
    , ExecuteCommandParams (..)
    , DiagnosticSeverity (..)
    , DiagnosticTag (..)
    , DocumentLink (..)
    , DocumentLinkParams (..)
    , DocumentSymbolParams (..)
    , FoldingRange (..)
    , FoldingRangeParams (..)
    , Hover (..)
    , SemanticTokens (..)
    , SemanticTokensParams (..)
    , SymbolInformation (..)
    , LogMessageParams (LogMessageParams)
    , TextEdit (..)
    , getUri
    , MarkupContent (..)
    , Definition (..)
    , Location (..)
    , Position (..)
    , Range (..)
    , SetTraceParams (SetTraceParams)
    , ShowMessageParams (ShowMessageParams)
#if MIN_VERSION_lsp_types(2,2,0)
    , TraceValue (..)
#else
    , TraceValues (..)
#endif
    , TextDocumentContentChangeEvent (..)
    , TextDocumentIdentifier (..)
    , TextDocumentItem (..)
    , TextDocumentPositionParams (..)
    , DidOpenTextDocumentParams (..)
    , Uri (..)
    , WorkspaceEdit (..)
    , type (|?) (..)
    , toEither
    )
#if MIN_VERSION_lsp_types(2,2,0)
import Language.LSP.Protocol.Types
    ( TextDocumentContentChangeWholeDocument (..)
    )
#else
import Data.Row ((.==))
#endif
import Language.LSP.Protocol.Lens (result)
import qualified Language.LSP.Protocol.Lens as LSP.Lens
import Test.Tasty
import Test.Tasty.Hspec

#if MIN_VERSION_lsp_types(2,3,0)
import Language.LSP.Test hiding (fullLatestClientCaps)
#else
import Language.LSP.Test
#endif

#if MIN_VERSION_tasty_hspec(1,1,7)
import Test.Hspec
#endif

import qualified Data.Aeson         as Aeson
import qualified Data.Map.Strict    as Map
import Data.Default               (def)
import Dhall.LSP.Backend.Diagnostics (clipUserText, stripTrailingComments)
import Dhall.LSP.Backend.Typing (scopedNormalize)
import Dhall.LSP.State
    ( CacheCheckout (..)
    , ServerConfig (..)
    , beginAnalysis
    , checkoutShared
    , closeDocument
    , commitAnalysis
    , commitShared
    , emptySharedCache
    , forgetAnalyses
    , invalidatePathShared
    , invalidateShared
    , lookupDocument
    , newDocuments
    , parserImplementationFromConfig
    , resetShared
    , snapGeneration
    )
import Dhall.Parser
    ( ParserImplementation (HappyParser, MegaparsecParser)
    , Src
    , exprFromText
    )
import qualified Dhall
import Dhall.Core (Expr)
import qualified Dhall.Core
import qualified Dhall.Import            as Import
import qualified Dhall.LSP.Backend.Dhall as Backend
import qualified Dhall.LSP.Handlers      as Handlers
import qualified Dhall.Map
import System.Directory
    ( createDirectoryIfMissing
    , createFileLink
    , getTemporaryDirectory
    , removePathForcibly
    )
import System.FilePath                   (takeDirectory, (</>))
import Dhall.Pretty               (CharacterSet (..), ChooseCharacterSet (..))
import System.Environment          (lookupEnv, setEnv, unsetEnv)
import System.IO                   (IOMode (WriteMode), hPutStr, withBinaryFile)
import qualified Data.Text       as T
import qualified GHC.IO.Encoding
import qualified Language.LSP.Protocol.Capabilities
import qualified Language.LSP.Protocol.Message as LSP

itemLabel :: CompletionItem -> T.Text
itemLabel (CompletionItem { _label = label }) = label

actionTitle :: CodeAction -> T.Text
actionTitle (CodeAction { _title = title_ }) = title_

baseDir :: FilePath -> FilePath
baseDir d = "tests/fixtures/" <> d

fullLatestClientCaps :: ClientCapabilities
#if MIN_VERSION_lsp_types(2,3,0)
fullLatestClientCaps = Language.LSP.Protocol.Capabilities.fullLatestClientCaps
#else
fullLatestClientCaps = Language.LSP.Protocol.Capabilities.fullCaps
#endif

hoveringSpec :: FilePath -> Spec
hoveringSpec dir =
  describe "Dhall.Hover" $ do
    it "reports types on hover"
      $ runSession "dhall-lsp-server" fullLatestClientCaps dir
      $ do
        docId <- openDoc "Types.dhall" "dhall"
        let typePos = Position 0 5
            functionPos = Position 2 7
            extractContents = toEither . _contents . fromJust
            getValue = T.unpack . _value
        typeHover <- getHover docId typePos
        funcHover <- getHover docId functionPos
        liftIO $ do
          case (extractContents typeHover, extractContents funcHover) of
            (Left typeContent, Left functionContent) -> do
              getValue typeContent `shouldBe` "Type"
              getValue functionContent `shouldBe` "\8704(_isAdmin : Bool) \8594 { home : Text, name : Text }"
            _ -> error "test failed"
          pure ()
    -- The imported file is itself a let block.  After resolution that block
    -- keeps the source span of the import path, which is not a let.  Hover in
    -- the importing file used to fail for the whole file.
    it "reports a type beside an imported let block"
      $ runSession "dhall-lsp-server" fullLatestClientCaps dir
      $ do
        docId <- openDoc "ImportLet.dhall" "dhall"
        let limitPos = Position 4 5
            importedPos = Position 2 6
        limitHover <- getHover docId limitPos
        importedHover <- getHover docId importedPos
        liftIO $ do
          hoverText limitHover `shouldBe` "Natural"
          hoverText importedHover `shouldBe` "Natural"
    -- LargeType.dhall's type prints at about 63KB, past the 16KiB cap, but it
    -- is the same record nested inside itself.  CSE fits the whole type under
    -- the cap, so the hover is that compact type and is not cut off.
    it "compacts a duplicated type under the output cap"
      $ runSession "dhall-lsp-server" fullLatestClientCaps dir
      $ do
        docId <- openDoc "LargeType.dhall" "dhall"
        hover <- getHover docId (Position 49 6)
        liftIO $ do
          let text = hoverContents hover
          T.isInfixOf "let _T" text `shouldBe` True
          T.isInfixOf "{ l :" text `shouldBe` True
          T.isInfixOf "Natural" text `shouldBe` True
          T.isSuffixOf "…" text `shouldBe` False
          (T.length text < 16 * 1024) `shouldBe` True
    -- Each field has a distinct name and the field type is a builtin, so CSE
    -- has nothing to hoist.  The rendered type is still past the 16KiB cap.
    it "truncates a wide type that CSE does not shrink"
      $ runSession "dhall-lsp-server" fullLatestClientCaps dir
      $ do
        docId <- openDoc "Types.dhall" "dhall"
        let field i =
                "f"
                    <> T.justifyRight 4 '0' (T.pack (show i))
                    <> " = \"\""
            src =
                "let x = { "
                    <> T.intercalate ", " (map field [0 .. 1999 :: Int])
                    <> " }\nin x\n"
            replacement =
#if MIN_VERSION_lsp_types(2,2,0)
                TextDocumentContentChangeEvent
                    (InR (TextDocumentContentChangeWholeDocument src))
#else
                TextDocumentContentChangeEvent (InR (#text .== src))
#endif
        changeDoc docId [replacement]
        hover <- getHover docId (Position 0 4)
        liftIO $ do
          let text = hoverContents hover
          T.take 14 text `shouldBe` "{ f0000 : Text"
          T.isInfixOf "let " text `shouldBe` False
          T.isSuffixOf "…" text `shouldBe` True
          T.length text `shouldSatisfy`
              (\n -> n <= 16 * 1024 + 1 && n >= 16 * 1024 - 64)
    -- A trailing syntax error must not take down hover for the part of the
    -- document that still matches the last good parse.
    it "reports types on hover while the document has a syntax error"
      $ runSession "dhall-lsp-server" fullLatestClientCaps dir
      $ do
        docId <- openDoc "Types.dhall" "dhall"
        _ <- waitForDiagnostics
        let replacement =
#if MIN_VERSION_lsp_types(2,2,0)
                TextDocumentContentChangeEvent
                    (InR (TextDocumentContentChangeWholeDocument
                        "let User = { name : Text, home : Text }\n\nlet mkUser =\n        \955(_isAdmin : Bool)\n      \8594       if _isAdmin\n\n        then  { name = \"admin\", home = \"/home/admin\" }\n\n        else  { name = \"default\", home = \"/home/user\" }\n\nin  mkUser True : User $\n"))
#else
                TextDocumentContentChangeEvent (InR (#text .== "let User = { name : Text, home : Text }\n\nlet mkUser =\n        \955(_isAdmin : Bool)\n      \8594       if _isAdmin\n\n        then  { name = \"admin\", home = \"/home/admin\" }\n\n        else  { name = \"default\", home = \"/home/user\" }\n\nin  mkUser True : User $\n"))
#endif
        changeDoc docId [replacement]
        let waitForParser = do
                diags <- waitForDiagnostics
                if any (\d -> _source d == Just "Dhall.Parser") diags
                    then return ()
                    else waitForParser
        waitForParser
        hover <- getHover docId (Position 0 5)
        liftIO $ hoverText hover `shouldBe` "Type"
    it "reports types on hover while the document has a type error" $
      runSession "dhall-lsp-server" fullLatestClientCaps dir $ do
        docId <- openDoc "DespiteError.dhall" "dhall"
        _ <- waitForDiagnosticsSource "Dhall.TypeCheck"
        hover <- getHover docId (Position 0 5)
        liftIO $ hoverText hover `shouldBe` "Type"
    it "reports types on hover while an import is missing" $
      runSession "dhall-lsp-server" fullLatestClientCaps dir $ do
        docId <- openDoc "DespiteImport.dhall" "dhall"
        _ <- waitForDiagnosticsSource "Dhall.Import"
        hover <- getHover docId (Position 2 5)
        liftIO $ hoverText hover `shouldBe` "Type"
    it "reports a type after a tab" $
      inWorkspace "hover-tab" [("main.dhall", "\tlet x = 1\nin x\n")] $ \_ -> do
        docId <- openDoc "main.dhall" "dhall"
        _ <- diagnosticsFor docId
        hover <- getHover docId (Position 0 5)
        liftIO $ hoverText hover `shouldBe` "Natural"

hoverContents :: Maybe Hover -> T.Text
hoverContents Nothing = error "no hover"
hoverContents (Just hover) =
  case toEither (_contents hover) of
    Left content -> _value content
    Right _ -> error "hover was not plain text"

hoverText :: Maybe Hover -> String
hoverText = T.unpack . hoverContents

lintingSpec :: FilePath -> Spec
lintingSpec fixtureDir =
  describe "Dhall.Lint" $ do
    it "reports unused bindings"
      $ runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir
      $ do
        _ <- openDoc "UnusedBindings.dhall" "dhall"

        diags <- waitForDiagnosticsSource "Dhall.Lint"

        liftIO $ diags `shouldBe`
            [ Diagnostic
                { _range = Range
                    {_start = Position { _line = 2, _character = 4 }
                    , _end = Position { _line = 2, _character = 7 }
                    }
                , _severity = Just DiagnosticSeverity_Hint
                , _code = Nothing
                , _codeDescription = Nothing
                , _source = Just "Dhall.Lint"
                , _message = "Unused let binding 'bob'"
                , _tags = Just [DiagnosticTag_Unnecessary]
                , _relatedInformation = Nothing
                , _data_ = Nothing
                }
            , Diagnostic
                { _range = Range
                    { _start = Position { _line = 4, _character = 4 }
                    , _end = Position { _line = 4, _character = 8 }
                    }
                , _severity = Just DiagnosticSeverity_Hint
                , _code = Nothing
                , _codeDescription = Nothing
                , _source = Just "Dhall.Lint"
                , _message = "Unused let binding 'carl'"
                , _tags = Just [DiagnosticTag_Unnecessary]
                , _relatedInformation = Nothing
                , _data_ = Nothing
                }
            ]

        pure ()
    it "reports multiple hints"
      $ runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir
      $ do
        _ <- openDoc "SuperfluousIn.dhall" "dhall"
        diags <- waitForDiagnosticsSource "Dhall.Lint"
        liftIO $ length diags `shouldBe` 2
        let diag1 = head diags
            diag2 = diags !! 1
        liftIO $ do
          _severity diag1 `shouldBe` Just DiagnosticSeverity_Hint
          T.unpack (_message diag1) `shouldContain` "Superfluous 'in'"
          _severity diag2 `shouldBe` Just DiagnosticSeverity_Hint
          T.unpack (_message diag2) `shouldContain` "Unused let binding"

codeCompletionSpec :: FilePath -> Spec
codeCompletionSpec fixtureDir =
  describe "Dhall.Completion" $ do
    it "suggests user defined types"
      $ runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir
      $ do
        docId <- openDoc "CustomTypes.dhall" "dhall"
        cs <- getCompletions docId (Position {_line = 2, _character = 35})
        liftIO $ do
          let firstItem = head cs
          itemLabel firstItem `shouldBe` "Config"
          _detail firstItem `shouldBe` Just "Type"
    it "suggests user defined functions"
      $ runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir
      $ do
        docId <- openDoc "CustomFunctions.dhall" "dhall"
        cs <- getCompletions docId (Position {_line = 6, _character = 7})
        liftIO $ do
          let firstItem = head cs
          itemLabel firstItem `shouldBe` "makeUser"
          _detail firstItem `shouldBe` Just "\8704(user : Text) \8594 { home : Text }"
    it "suggests user defined bindings"
      $ runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir
      $ do
        docId <- openDoc "Bindings.dhall" "dhall"
        cs <- getCompletions docId (Position {_line = 0, _character = 59})
        liftIO $ do
          let firstItem = head cs
          itemLabel firstItem `shouldBe` "bob"
          _detail firstItem `shouldBe` Just "Text"
    it "suggests functions from imports"
      $ runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir
      $ do
        docId <- openDoc "ImportedFunctions.dhall" "dhall"
        cs <- getCompletions docId (Position {_line = 0, _character = 33})
        liftIO $ do
          let [ firstItem, secondItem ] = cs
          itemLabel firstItem `shouldBe` "`make user`"
          itemLabel secondItem `shouldBe` "makeUser"
          _detail firstItem `shouldBe` Just "\8704(user : Text) \8594 { home : Text }"
          _detail secondItem `shouldBe` Just "\8704(user : Text) \8594 { home : Text }"
    it "suggests union alternatives"
      $ runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir
      $ do
        docId <- openDoc "Union.dhall" "dhall"
        cs <- getCompletions docId (Position {_line = 2, _character = 10})
        liftIO $ do
          let [ firstItem, secondItem ] = cs
          itemLabel firstItem `shouldBe` "A"
          itemLabel secondItem `shouldBe` "`B C`"
          _detail firstItem `shouldBe` Just "\8704(A : Text) \8594 < A : Text | `B C` >"
          _detail secondItem `shouldBe` Just "< A : Text | `B C` >"
    it "suggests a field of an applied function" $
      runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
        docId <- openDoc "RecordApp.dhall" "dhall"
        cs <- getCompletions docId (Position {_line = 0, _character = 32})
        liftIO $ do
          let labels = map itemLabel cs
          labels `shouldContain` ["a"]
    it "suggests constructors of a union expression" $
      runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
        docId <- openDoc "UnionExpr.dhall" "dhall"
        cs <- getCompletions docId (Position {_line = 0, _character = 10})
        liftIO $ do
          let labels = map itemLabel cs
          labels `shouldContain` ["A", "B"]
    it "suggests record fields while the document is incomplete" $
      runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
        docId <- openDoc "IncompleteRecord.dhall" "dhall"
        cs <- getCompletions docId (Position {_line = 0, _character = 18})
        liftIO $ do
          let labels = map itemLabel cs
          labels `shouldContain` ["a"]
    it "suggests union constructors while the document is incomplete" $
      runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
        docId <- openDoc "IncompleteUnion.dhall" "dhall"
        cs <- getCompletions docId (Position {_line = 0, _character = 18})
        liftIO $ do
          let labels = map itemLabel cs
          labels `shouldContain` ["A", "B"]
    it "suggests identifiers while the document is incomplete" $
      runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
        docId <- openDoc "IncompleteBindings.dhall" "dhall"
        cs <- getCompletions docId (Position {_line = 0, _character = 59})
        liftIO $ do
          let labels = map itemLabel cs
          labels `shouldContain` ["alice"]

diagnosticsSpec :: FilePath -> Spec
diagnosticsSpec fixtureDir = do
  describe "Dhall.TypeCheck" $ do
    it "reports unbound variables"
      $ runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir
      $ do
        _ <- openDoc "UnboundVar.dhall" "dhall"
        [diag] <- waitForDiagnosticsSource "Dhall.TypeCheck"
        liftIO $ do
          _severity diag `shouldBe` Just DiagnosticSeverity_Error
          T.unpack (_message diag) `shouldContain` "Unbound variable"
    it "reports wrong type"
      $ runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir
      $ do
        _ <- openDoc "WrongType.dhall" "dhall"
        [diag] <- waitForDiagnosticsSource "Dhall.TypeCheck"
        liftIO $ do
          _severity diag `shouldBe` Just DiagnosticSeverity_Error
          T.unpack (_message diag) `shouldContain` "Expression doesn't match annotation"
    it "shows both sides of a failed assertion" $
      runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
        docId <- openDoc "Assert.dhall" "dhall"
        [diag@Diagnostic { _range = diagRange }] <- waitForDiagnosticsSource "Dhall.TypeCheck"
        hover <- getHover docId (Position 0 18)
        actions <- getCodeActions docId diagRange
        liftIO $ do
          let diagText = T.unpack (_message diag)
          diagText `shouldContain` "[ 1, 2 ]"
          diagText `shouldContain` "[ 1, 1 ]"
          hoverText hover `shouldBe` "Natural"
          hoverText hover `shouldNotContain` "Assertion failed"
          let found =
                [ codeAction
                | InR codeAction <- actions
                , actionTitle codeAction == "Explain error"
                ]
          length found `shouldBe` 1
          case head found of
            CodeAction { _command = Just Command { _arguments = Just (_ : rangeArg : _) } } ->
              Aeson.fromJSON rangeArg `shouldBe` Aeson.Success diagRange
            _ ->
              expectationFailure "Explain error should carry the diagnostic range"
    it "names both types of an equivalence mismatch" $
      runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
        docId <- openDoc "EquivTypes.dhall" "dhall"
        [diag] <- waitForDiagnosticsSource "Dhall.TypeCheck"
        hover <- getHover docId (Position 0 17)
        liftIO $ do
          let diagText = T.unpack (_message diag)
          diagText `shouldContain` "different types"
          diagText `shouldContain` "Natural"
          diagText `shouldContain` "Bool"
          hoverText hover `shouldBe` "Natural"
    it "offers Explain error for the diagnostic under an empty cursor" $
      runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
        docId <- openDoc "Assert.dhall" "dhall"
        [diag@Diagnostic { _range = diagRange }] <- waitForDiagnosticsSource "Dhall.TypeCheck"
        let Range start _ = diagRange
        rsp <- request LSP.SMethod_TextDocumentCodeAction CodeActionParams
            { _workDoneToken = Nothing
            , _partialResultToken = Nothing
            , _textDocument = docId
            , _range = Range start start
            , _context = CodeActionContext
                { _diagnostics = [diag]
                , _only = Nothing
                , _triggerKind = Nothing
                }
            }
        let actions = case rsp ^. result of
                Right (InL xs) -> xs
                _ -> []
        liftIO $ do
          let found =
                [ codeAction
                | InR codeAction <- actions
                , actionTitle codeAction == "Explain error"
                ]
          length found `shouldBe` 1
    it "keeps an earlier type error when a later edit breaks the syntax" $
      runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
        docId <- openDoc "AssertComment.dhall" "dhall"
        [Diagnostic { _range = assertRange }] <- waitForDiagnosticsSource "Dhall.TypeCheck"
        -- The trailing comment is not part of the underline.
        liftIO $ assertRange `shouldBe` Range (Position 0 8) (Position 0 34)
        let replacement =
#if MIN_VERSION_lsp_types(2,2,0)
                TextDocumentContentChangeEvent
                    (InR (TextDocumentContentChangeWholeDocument
                        "let _ = assert : [1, 2] === [1, 1] -- check\n\nin 0 $\n"))
#else
                TextDocumentContentChangeEvent (InR (#text .== "let _ = assert : [1, 2] === [1, 1] -- check\n\nin 0 $\n"))
#endif
        changeDoc docId [replacement]
        let waitForParser = do
                diags <- waitForDiagnostics
                if any (\d -> _source d == Just "Dhall.Parser") diags
                    then return diags
                    else waitForParser
        diags <- waitForParser
        liftIO $ do
          let sources = map _source diags
          sources `shouldContain` [Just "Dhall.Parser"]
          [Diagnostic { _range = keptRange }] <- return
            [ d | d <- diags, _source d == Just "Dhall.TypeCheck" ]
          keptRange `shouldBe` assertRange
    -- Same as above, but the type error is introduced by an edit after a
    -- clean open.  The background analysis of the first edit must publish
    -- its result into the shared error state, or the second edit has no
    -- earlier error to preserve.
    it "keeps a type error introduced by an edit when a later edit breaks the syntax" $
      runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
        docId <- openDoc "CleanStart.dhall" "dhall"
        _ <- waitForDiagnostics
        let edit1 =
#if MIN_VERSION_lsp_types(2,2,0)
                TextDocumentContentChangeEvent
                    (InR (TextDocumentContentChangeWholeDocument
                        "let _ = assert : [1, 2] === [1, 1] -- check\n\nin 0\n"))
#else
                TextDocumentContentChangeEvent (InR (#text .== "let _ = assert : [1, 2] === [1, 1] -- check\n\nin 0\n"))
#endif
        changeDoc docId [edit1]
        [Diagnostic { _range = assertRange }] <- waitForDiagnosticsSource "Dhall.TypeCheck"
        let edit2 =
#if MIN_VERSION_lsp_types(2,2,0)
                TextDocumentContentChangeEvent
                    (InR (TextDocumentContentChangeWholeDocument
                        "let _ = assert : [1, 2] === [1, 1] -- check\n\nin 0 $\n"))
#else
                TextDocumentContentChangeEvent (InR (#text .== "let _ = assert : [1, 2] === [1, 1] -- check\n\nin 0 $\n"))
#endif
        changeDoc docId [edit2]
        let waitForParser = do
                diags <- waitForDiagnostics
                if any (\d -> _source d == Just "Dhall.Parser") diags
                    then return diags
                    else waitForParser
        diags <- waitForParser
        liftIO $ do
          [Diagnostic { _range = keptRange }] <- return
            [ d | d <- diags, _source d == Just "Dhall.TypeCheck" ]
          keptRange `shouldBe` assertRange
  describe "Dhall.Import" $ do
    it "reports invalid imports"
      $ runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir
      $ do
        _ <- openDoc "InvalidImport.dhall" "dhall"
        [diag] <- waitForDiagnosticsSource "Dhall.Import"
        liftIO $ do
          _severity diag `shouldBe` Just DiagnosticSeverity_Error
          T.unpack (_message diag) `shouldContain` "Invalid input"
    it "reports missing imports"
      $ runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir
      $ do
        _ <- openDoc "MissingImport.dhall" "dhall"
        [diag] <- waitForDiagnosticsSource "Dhall.Import"
        liftIO $ do
          _severity diag `shouldBe` Just DiagnosticSeverity_Error
          T.unpack (_message diag) `shouldContain` "Missing file"
    it "accepts a duplicated import"
      $ runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir
      $ do
        _ <- openDoc "DuplicateImport.dhall" "dhall"
        diags <- waitForDiagnostics
        liftIO $ diags `shouldBe` []
    it "reports a type error in a duplicated import"
      $ runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir
      $ do
        _ <- openDoc "DuplicateImportError.dhall" "dhall"
        [diag] <- waitForDiagnosticsSource "Dhall.TypeCheck"
        liftIO $ do
          _severity diag `shouldBe` Just DiagnosticSeverity_Error
          T.unpack (_message diag) `shouldContain` "Expression doesn't match annotation"
    it "accepts a ? expression that keeps the right arm"
      $ runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir
      $ do
        _ <- openDoc "AltRight.dhall" "dhall"
        diags <- waitForDiagnostics
        liftIO $ diags `shouldBe` []
    it "keeps a ? arm after reopening a cached file"
      $ runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir
      $ do
        _ <- openDoc "AltRight.dhall" "dhall"
        _ <- waitForDiagnostics
        _ <- openDoc "DuplicateImport.dhall" "dhall"
        _ <- waitForDiagnostics
        _ <- openDoc "AltRight.dhall" "dhall"
        diags <- waitForDiagnostics
        liftIO $ diags `shouldBe` []
    it "drops a ? arm after the file is invalidated"
      $ runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir
      $ do
        docId <- openDoc "AltRight.dhall" "dhall"
        _ <- waitForDiagnostics
        let replacement =
#if MIN_VERSION_lsp_types(2,2,0)
                TextDocumentContentChangeEvent
                    (InR (TextDocumentContentChangeWholeDocument "./NonExistent.dhall\n"))
#else
                TextDocumentContentChangeEvent (InR (#text .== "./NonExistent.dhall\n"))
#endif
        changeDoc docId [replacement]
        [diag] <- waitForDiagnosticsSource "Dhall.Import"
        liftIO $ do
          _severity diag `shouldBe` Just DiagnosticSeverity_Error
          T.unpack (_message diag) `shouldContain` "Missing file"
  describe "Dhall.Parser"
    $ it "reports invalid syntax"
    $ runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir
    $ do
      _ <- openDoc "InvalidSyntax.dhall" "dhall"
      [diag] <- waitForDiagnosticsSource "Dhall.Parser"
      liftIO $ _severity diag `shouldBe` Just DiagnosticSeverity_Error

stabilitySpec :: FilePath -> Spec
stabilitySpec fixtureDir =
  describe "Stability" $ do
    it "survives a failing remote import" $
      runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
        docId <- openDoc "RemoteImport.dhall" "dhall"
        [diag] <- waitForDiagnosticsSource "Dhall.Import"
        liftIO $ _severity diag `shouldBe` Just DiagnosticSeverity_Error
        -- The server must still answer requests after the failure.
        hover <- getHover docId (Position 0 0)
        liftIO $ hover `shouldBe` Nothing
    it "accepts a $/setTrace notification" $
      runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
        _ <- openDoc "UnboundVar.dhall" "dhall"
        sendNotification LSP.SMethod_SetTrace
#if MIN_VERSION_lsp_types(2,2,0)
            (SetTraceParams TraceValue_Off)
#else
            (SetTraceParams TraceValues_Off)
#endif
        [diag] <- waitForDiagnosticsSource "Dhall.TypeCheck"
        liftIO $ _severity diag `shouldBe` Just DiagnosticSeverity_Error

configSpec :: Spec
configSpec =
  describe "ServerConfig" $ do
    it "uses defaults for null" $
      Aeson.fromJSON Aeson.Null `shouldBe` Aeson.Success (def :: ServerConfig)
    it "uses defaults for an empty object" $
      Aeson.fromJSON (Aeson.object []) `shouldBe` Aeson.Success (def :: ServerConfig)
    it "uses defaults for a null section" $
      Aeson.fromJSON (Aeson.object ["vscode-dhall-lsp-server" Aeson..= Aeson.Null])
        `shouldBe` Aeson.Success (def :: ServerConfig)
    it "reads the character set and output size" $ do
      let parsed =
            Aeson.fromJSON
              (Aeson.object
                [ "vscode-dhall-lsp-server" Aeson..= Aeson.object
                    [ "character-set" Aeson..= ("ascii" :: T.Text)
                    , "maxOutputSize" Aeson..= (42 :: Int)
                    ]
                ])
      parsed `shouldBe`
        Aeson.Success (def { chosenCharacterSet = Specify ASCII, maxOutputSize = 42 } :: ServerConfig)
    it "reads CSE settings" $ do
      let parsed =
            Aeson.fromJSON
              (Aeson.object
                [ "vscode-dhall-lsp-server" Aeson..= Aeson.object
                    [ "cseEnabled" Aeson..= False
                    , "cseMinSize" Aeson..= (7 :: Int)
                    ]
                ])
      parsed `shouldBe`
        Aeson.Success (def { cseEnabled = False, cseMinSize = 7 } :: ServerConfig)
    it "reads noRemote" $ do
      let parsed =
            Aeson.fromJSON
              (Aeson.object
                [ "vscode-dhall-lsp-server" Aeson..= Aeson.object
                    [ "noRemote" Aeson..= True ]
                ])
      parsed `shouldBe`
        Aeson.Success (def { noRemote = True } :: ServerConfig)
    it "reads megaparsec" $ do
      let parsed =
            Aeson.fromJSON
              (Aeson.object
                [ "vscode-dhall-lsp-server" Aeson..= Aeson.object
                    [ "megaparsec" Aeson..= True ]
                ])
      parsed `shouldBe`
        Aeson.Success (def { megaparsec = True } :: ServerConfig)
    it "defaults megaparsec to off" $
      Aeson.fromJSON (Aeson.object [])
        `shouldBe` Aeson.Success (def { megaparsec = False } :: ServerConfig)
    it "megaparsec selects the legacy parser" $ do
      -- Happy rejects this; the character-level Megaparsec parser accepts it.
      let snippet = "let x = 3let y = x in y"
      parserImplementationFromConfig (def { megaparsec = True })
        `shouldBe` MegaparsecParser
      parserImplementationFromConfig def
        `shouldBe` HappyParser
      case Backend.parse HappyParser snippet of
        Left _ ->
          pure ()
        Right _ ->
          expectationFailure "Happy parser accepted a Megaparsec-only input"
      case Backend.parse MegaparsecParser snippet of
        Right _ ->
          pure ()
        Left _ ->
          expectationFailure "Megaparsec parser rejected the input"
    it "reads logging toggles" $ do
      let parsed =
            Aeson.fromJSON
              (Aeson.object
                [ "vscode-dhall-lsp-server" Aeson..= Aeson.object
                    [ "logImport" Aeson..= False
                    , "logTypecheck" Aeson..= False
                    , "logNF" Aeson..= False
                    ]
                ])
      parsed `shouldBe`
        Aeson.Success (def { logImport = False, logTypecheck = False, logNF = False } :: ServerConfig)
    it "rejects a malformed section" $
      case Aeson.fromJSON (Aeson.object ["vscode-dhall-lsp-server" Aeson..= (5 :: Int)]) of
        Aeson.Error _ -> return ()
        Aeson.Success c ->
          expectationFailure ("expected a parse error, got " ++ show (c :: ServerConfig))

commentTrimSpec :: Spec
commentTrimSpec =
  describe "stripTrailingComments" $ do
    it "trims trailing whitespace" $
      stripTrailingComments "1 + 2  \n" `shouldBe` "1 + 2"
    it "trims a trailing line comment" $
      stripTrailingComments "1 + 2 -- check" `shouldBe` "1 + 2"
    it "trims a trailing block comment" $
      stripTrailingComments "1 + 2 {- check -}" `shouldBe` "1 + 2"
    it "trims nested comments in sequence" $
      stripTrailingComments "x {- a {- b -} c -} -- d" `shouldBe` "x"
    it "keeps -- inside a string" $
      stripTrailingComments "\"a--b\"" `shouldBe` "\"a--b\""
    it "keeps -- inside a multi-line string" $
      stripTrailingComments "'' a--b ''" `shouldBe` "'' a--b ''"

clipTextSpec :: Spec
clipTextSpec =
  describe "clipUserText" $ do
    it "keeps a short message" $
      clipUserText "ok" `shouldBe` "ok"
    it "cuts a message at 2048 characters" $ do
      let long = T.replicate 3000 "a"
          clipped = clipUserText long
      T.length clipped `shouldBe` 2049
      T.last clipped `shouldBe` '…'

documentLinkSpec :: Spec
documentLinkSpec =
  describe "document links" $
    it "logs the URI and the parse error location" $
      case Backend.parse HappyParser "let x = \n" of
        Right _ ->
          expectationFailure "expected a parse error"
        Left err -> do
          let logged = Handlers.documentLinkParseError (Uri "file:///tmp/broken.dhall") err
          T.unpack logged `shouldContain` "file:///tmp/broken.dhall"
          T.unpack logged `shouldContain` "line 1, column 9"

foldingSpec :: FilePath -> Spec
foldingSpec fixtureDir =
  describe "folding" $ do
    it "folds a record, a list, an if and a merge" $
      runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
        docId <- openDoc "Regions.dhall" "dhall"
        rsp <- request LSP.SMethod_TextDocumentFoldingRange FoldingRangeParams
            { _workDoneToken = Nothing
            , _partialResultToken = Nothing
            , _textDocument = docId
            }
        let ranges = case rsp ^. result of
                Right (InL xs) -> xs
                _ -> []
        liftIO $ do
            let pairs = map (\r -> (_startLine r, _endLine r)) ranges
            pairs `shouldContain` [(0, 3)]
            pairs `shouldContain` [(1, 3)]
            pairs `shouldContain` [(5, 7)]
            pairs `shouldContain` [(9, 11)]
            pairs `shouldContain` [(13, 17)]
    it "folds each let in a multi-let chain" $
      runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
        docId <- openDoc "Consecutive.dhall" "dhall"
        rsp <- request LSP.SMethod_TextDocumentFoldingRange FoldingRangeParams
            { _workDoneToken = Nothing
            , _partialResultToken = Nothing
            , _textDocument = docId
            }
        let ranges = case rsp ^. result of
                Right (InL xs) -> xs
                _ -> []
        liftIO $
            map (\r -> (_startLine r, _endLine r)) ranges
                `shouldContain` [(0, 1), (2, 3)]
    it "folds a record without a same-line field projection" $
      runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
        docId <- openDoc "RecordField.dhall" "dhall"
        rsp <- request LSP.SMethod_TextDocumentFoldingRange FoldingRangeParams
            { _workDoneToken = Nothing
            , _partialResultToken = Nothing
            , _textDocument = docId
            }
        let ranges = case rsp ^. result of
                Right (InL xs) -> xs
                _ -> []
            recordFold = [ r | r <- ranges, _startLine r == 0 ]
        liftIO $ do
            recordFold `shouldSatisfy` (not . null)
            let r = head recordFold
            _endLine r `shouldBe` 1
            _endCharacter r `shouldSatisfy` isJust
            -- `, b = 2 }.a` — the fold must stop at `}`, not at the end of `.a`.
            let Just endCol = _endCharacter r
            endCol `shouldSatisfy` (< 11)

-- | Open a file, replace it, and wait until the new diagnostics arrive.
--   The bound is a tripwire for a stuck analysis, not a performance target.
editReplaySpec :: FilePath -> Spec
editReplaySpec dir =
  describe "edit replay" $
    it "publishes diagnostics after a change" $
      runSession "dhall-lsp-server" fullLatestClientCaps dir $ do
        docId <- openDoc "UnboundVar.dhall" "dhall"
        _ <- waitForDiagnostics
        started <- liftIO getCurrentTime
        let replacement =
#if MIN_VERSION_lsp_types(2,2,0)
                TextDocumentContentChangeEvent
                    (InR (TextDocumentContentChangeWholeDocument "1\n"))
#else
                TextDocumentContentChangeEvent (InR (#text .== "1\n"))
#endif
        changeDoc docId [replacement]
        _ <- waitForDiagnostics
        finished <- liftIO getCurrentTime
        liftIO $ diffUTCTime finished started `shouldSatisfy` (< 30)

main :: IO ()
main = do
  GHC.IO.Encoding.setLocaleEncoding GHC.IO.Encoding.utf8
  diagnostics <- testSpec "Diagnostics" (diagnosticsSpec (baseDir "diagnostics"))
  linting <- testSpec "Linting" (lintingSpec (baseDir "linting"))
  completion <- testSpec "Completion" (codeCompletionSpec (baseDir "completion"))
  hovering <- testSpec "Hovering" (hoveringSpec (baseDir "hovering"))
  replay <- testSpec "Edit replay" (editReplaySpec (baseDir "diagnostics"))
  definition <- testSpec "Definition" (definitionSpec (baseDir "definition"))
  folding <- testSpec "Folding" (foldingSpec (baseDir "folding"))
  unfreeze <- testSpec "Unfreeze" (unfreezeSpec (baseDir "unfreeze"))
  organize <- testSpec "Organize" (organizeSpec (baseDir "organize"))
  inline <- testSpec "Inline" (inlineSpec (baseDir "inline"))
  annotate <- testSpec "Annotate" (annotateSpec (baseDir "annotate"))
  normalize <- testSpec "Normalize" (normalizeSpec (baseDir "normalize"))
  stability <- testSpec "Stability" (stabilitySpec (baseDir "diagnostics"))
  config <- testSpec "Config" configSpec
  commentTrim <- testSpec "Comment trimming" commentTrimSpec
  clipText <- testSpec "Clip user text" clipTextSpec
  documentLink <- testSpec "Document links" documentLinkSpec
  logging <- testSpec "Logging" loggingSpec
  cacheReuse <- testSpec "Collected load cache" cacheReuseSpec
  analysis <- testSpec "Analysis" analysisSpec
  typing <- testSpec "Typing" typingSpec
  importErrors <- testSpec "Import errors" importErrorSpec
  renaming <- testSpec "Rename" renameSpec
  navigation <- testSpec "Navigation" navigationSpec
  hashes <- testSpec "Hashes" hashSpec
  defaultMain
    ( testGroup "Tests"
        [ diagnostics,
          linting,
          completion,
          hovering,
          replay,
          definition,
          folding,
          unfreeze,
          organize,
          inline,
          annotate,
          normalize,
          stability,
          config,
          commentTrim,
          clipText,
          documentLink,
          logging,
          cacheReuse,
          analysis,
          typing,
          importErrors,
          renaming,
          navigation,
          hashes
        ]
    )

-- | A fresh temporary directory holding @files@, removed afterwards.
withWorkspace :: String -> [(FilePath, String)] -> (FilePath -> IO a) -> IO a
withWorkspace name files action = do
  tmp <- getTemporaryDirectory
  let dir = tmp </> ("dhall-lsp-" <> name)
  bracket_
    (do removePathForcibly dir
        forM_ files $ \(file, contents) -> do
          createDirectoryIfMissing True (takeDirectory (dir </> file))
          writeFile (dir </> file) contents)
    (removePathForcibly dir)
    (action dir)

inWorkspace :: String -> [(FilePath, String)] -> (FilePath -> Session a) -> IO a
inWorkspace name files session =
  withWorkspace name files $ \dir -> runInDirectory dir (session dir)

-- | A session that also sees @window/showMessage@, which lsp-test drops by
--   default.
runInDirectory :: FilePath -> Session a -> IO a
runInDirectory =
  runSessionWithConfig
    (defaultConfig { ignoreLogNotifications = False })
    "dhall-lsp-server"
    fullLatestClientCaps

-- | Keep the server's caches and source copies inside @dir@.
withCacheHome :: FilePath -> IO a -> IO a
withCacheHome dir action =
  bracket
    (lookupEnv "XDG_CACHE_HOME" <* setEnv "XDG_CACHE_HOME" (dir </> "cache"))
    (maybe (unsetEnv "XDG_CACHE_HOME") (setEnv "XDG_CACHE_HOME"))
    (const action)

replaceDocument :: TextDocumentIdentifier -> T.Text -> Session ()
replaceDocument docId text =
  changeDoc docId
#if MIN_VERSION_lsp_types(2,2,0)
    [TextDocumentContentChangeEvent (InR (TextDocumentContentChangeWholeDocument text))]
#else
    [TextDocumentContentChangeEvent (InR (#text .== text))]
#endif

-- | The next diagnostics published for a document.
diagnosticsFor :: TextDocumentIdentifier -> Session [Diagnostic]
diagnosticsFor docId@(TextDocumentIdentifier uri_) = do
  notification <- skipManyTill anyMessage (message LSP.SMethod_TextDocumentPublishDiagnostics)
  let PublishDiagnosticsParams published _ diagnostics = notification ^. LSP.Lens.params
  if published == uri_
    then return diagnostics
    else diagnosticsFor docId

-- | The next message the server shows.  The LSP library's own complaint that
--   the client has no configuration is skipped.
nextShownMessage :: Session T.Text
nextShownMessage = do
  notification <- skipManyTill anyMessage (message LSP.SMethod_WindowShowMessage)
  let ShowMessageParams _ text = notification ^. LSP.Lens.params
  if "LSP: " `T.isPrefixOf` text
    then nextShownMessage
    else return text

runCommand :: T.Text -> [Aeson.Value] -> Session ()
runCommand name arguments_ = do
  _ <- sendRequest LSP.SMethod_WorkspaceExecuteCommand
        (ExecuteCommandParams Nothing name (Just arguments_))
  return ()

startOfDocument :: TextDocumentIdentifier -> TextDocumentPositionParams
startOfDocument docId =
  TextDocumentPositionParams { _textDocument = docId, _position = Position 0 0 }

definitionLocations :: TextDocumentIdentifier -> Position -> Session [Location]
definitionLocations docId position_ = do
  found <- getDefinitions docId position_
  return $ case found of
    InL (Definition (InL location)) -> [location]
    InL (Definition (InR locations)) -> locations
    _ -> []

semanticHash :: T.Text -> IO T.Text
semanticHash source = do
  normalForm <- Dhall.inputExpr source
  return $
    Import.hashExpressionToCode
      (Dhall.Core.alphaNormalize (Dhall.Core.denote normalForm))

analysisSpec :: Spec
analysisSpec =
  describe "Versioned analysis" $ do
    let uri_ = Uri "file:///analysis.dhall"
        publishTo ran snap = do
          modifyIORef' ran (+ (1 :: Int))
          return snap

    it "drops an analysis that a later one has overtaken" $ do
      documents <- newDocuments
      ran <- newIORef 0
      older <- beginAnalysis documents uri_ (Just 1) "1"
      newer <- beginAnalysis documents uri_ (Just 2) "2"
      commitAnalysis documents uri_ older (publishTo ran)
      readIORef ran >>= (`shouldBe` 0)
      commitAnalysis documents uri_ newer (publishTo ran)
      readIORef ran >>= (`shouldBe` 1)

    it "drops an analysis of a document that was closed and reopened" $ do
      documents <- newDocuments
      ran <- newIORef 0
      beforeClose <- beginAnalysis documents uri_ (Just 1) "1"
      closeDocument documents uri_ (return ())
      _ <- beginAnalysis documents uri_ (Just 1) "1"
      commitAnalysis documents uri_ beforeClose (publishTo ran)
      readIORef ran >>= (`shouldBe` 0)

    it "revokes a running analysis when earlier products are forgotten" $ do
      documents <- newDocuments
      ran <- newIORef 0
      started <- beginAnalysis documents uri_ (Just 1) "1"
      forgetAnalyses documents
      commitAnalysis documents uri_ started (publishTo ran)
      readIORef ran >>= (`shouldBe` 0)
      current <- lookupDocument documents uri_
      fmap snapGeneration current `shouldSatisfy` maybe False (> snapGeneration started)

    it "keeps cache entries committed by an overlapping analysis" $
      withWorkspace "merge-cache" [("a.dhall", "1\n"), ("b.dhall", "2\n")] $ \dir -> do
        Right parsedA <- return (Backend.parse HappyParser "./a.dhall\n")
        Right parsedB <- return (Backend.parse HappyParser "./b.dhall\n")
        negative <- newIORef mempty
        Right (loadedA, _, _, _) <-
          Backend.loadCollected
            Dhall.defaultEvaluateSettings
            Import.AllowRemoteImports
            (Backend.fileIdentifierFromFilePath (dir </> "left.dhall"))
            parsedA
            Backend.emptyCache
            negative
        Right (loadedB, _, _, _) <-
          Backend.loadCollected
            Dhall.defaultEvaluateSettings
            Import.AllowRemoteImports
            (Backend.fileIdentifierFromFilePath (dir </> "right.dhall"))
            parsedB
            Backend.emptyCache
            negative
        let checkout = checkoutShared emptySharedCache
            afterA = commitShared checkout loadedA emptySharedCache
            afterBoth = commitShared checkout loadedB afterA
            keys = Dhall.Map.keys . Backend.cachedSemantics . checkoutCache . checkoutShared
        length (keys afterBoth) `shouldSatisfy` (>= 2)

    it "does not bring back imports dropped during an analysis" $
      withWorkspace "resurrection" [("child.dhall", "1\n")] $ \dir -> do
        Right parsed <- return (Backend.parse HappyParser "./child.dhall\n")
        negative <- newIORef mempty
        Right (loaded, _, _, _) <-
          Backend.loadCollected
            Dhall.defaultEvaluateSettings
            Import.AllowRemoteImports
            (Backend.fileIdentifierFromFilePath (dir </> "parent.dhall"))
            parsed
            Backend.emptyCache
            negative
        let childId = Backend.fileIdentifierFromFilePath (dir </> "child.dhall")
            checkout = checkoutShared emptySharedCache
            committedOver shared =
              Dhall.Map.size . Backend.cachedSemantics . checkoutCache
                $ checkoutShared (commitShared checkout loaded shared)
        committedOver emptySharedCache `shouldSatisfy` (> 0)
        committedOver (invalidateShared childId emptySharedCache) `shouldBe` 0
        committedOver (resetShared emptySharedCache) `shouldBe` 0

    it "keeps a symlink alias invalid after an overlapping analysis commits" $
      withWorkspace "alias-invalidation"
        [ ("real.dhall", "1\n")
        , ("parent.dhall", "./link.dhall\n")
        ] $ \dir -> do
          createFileLink "real.dhall" (dir </> "link.dhall")
          Right parsed <- return (Backend.parse HappyParser "./link.dhall\n")
          negative <- newIORef mempty
          Right (loaded, _, _, _) <-
            Backend.loadCollected
              Dhall.defaultEvaluateSettings
              Import.AllowRemoteImports
              (Backend.fileIdentifierFromFilePath (dir </> "parent.dhall"))
              parsed
              Backend.emptyCache
              negative
          let checkout = checkoutShared emptySharedCache
              cachedSize shared =
                Dhall.Map.size . Backend.cachedSemantics . checkoutCache
                  $ checkoutShared shared
          cachedSize (commitShared checkout loaded emptySharedCache) `shouldSatisfy` (> 0)
          ref <- newIORef (commitShared checkout loaded emptySharedCache)
          invalidatePathShared (dir </> "real.dhall") ref
          atomicModifyIORef' ref $ \shared ->
            (commitShared checkout loaded shared, ())
          committed <- readIORef ref
          cachedSize committed `shouldBe` 0

    it "keeps a concurrent cache commit across path invalidation" $
      withWorkspace "concurrent-invalidate"
        [ ("a.dhall", "1\n")
        , ("b.dhall", "2\n")
        ] $ \dir -> do
          Right parsedA <- return (Backend.parse HappyParser "./a.dhall\n")
          Right parsedB <- return (Backend.parse HappyParser "./b.dhall\n")
          negative <- newIORef mempty
          Right (loadedA, _, _, _) <-
            Backend.loadCollected
              Dhall.defaultEvaluateSettings
              Import.AllowRemoteImports
              (Backend.fileIdentifierFromFilePath (dir </> "left.dhall"))
              parsedA
              Backend.emptyCache
              negative
          Right (loadedB, _, _, _) <-
            Backend.loadCollected
              Dhall.defaultEvaluateSettings
              Import.AllowRemoteImports
              (Backend.fileIdentifierFromFilePath (dir </> "right.dhall"))
              parsedB
              Backend.emptyCache
              negative
          let checkout = checkoutShared emptySharedCache
              keys shared =
                length
                  ( Dhall.Map.keys . Backend.cachedSemantics . checkoutCache
                      $ checkoutShared shared
                  )
          ref <- newIORef emptySharedCache
          atomicModifyIORef' ref $ \shared ->
            (commitShared checkout loadedA shared, ())
          atomicModifyIORef' ref $ \shared ->
            (commitShared checkout loadedB shared, ())
          committed <- readIORef ref
          keys committed `shouldSatisfy` (>= 2)
          invalidatePathShared (dir </> "a.dhall") ref
          remaining <- readIORef ref
          keys remaining `shouldBe` (keys committed - 1)

    it "keeps a concurrent reload after an overlapping analysis commits" $
      withWorkspace "reload-after-invalidate"
        [("child.dhall", "1\n")] $ \dir -> do
          Right parsed <- return (Backend.parse HappyParser "./child.dhall\n")
          negative <- newIORef mempty
          let parentId = Backend.fileIdentifierFromFilePath (dir </> "parent.dhall")
              childId = Backend.fileIdentifierFromFilePath (dir </> "child.dhall")
              loadNow cache =
                Backend.loadCollected
                  Dhall.defaultEvaluateSettings
                  Import.AllowRemoteImports
                  parentId
                  parsed
                  cache
                  negative
          Right (loadedA, _, _, _) <- loadNow Backend.emptyCache
          let checkoutA = checkoutShared emptySharedCache
              shared0 = commitShared checkoutA loadedA emptySharedCache
              checkoutStale = checkoutShared shared0
          ref <- newIORef shared0
          invalidatePathShared (dir </> "child.dhall") ref
          shared1 <- readIORef ref
          Right (loadedB, _, _, _) <-
            loadNow (checkoutCache (checkoutShared shared1))
          atomicModifyIORef' ref $ \shared ->
            (commitShared (checkoutShared shared1) loadedB shared, ())
          atomicModifyIORef' ref $ \shared ->
            (commitShared checkoutStale loadedA shared, ())
          committed <- readIORef ref
          Dhall.Map.member
            (Backend.identifierChained childId)
            (Backend.cachedSemantics (checkoutCache (checkoutShared committed)))
            `shouldBe` True

typingSpec :: Spec
typingSpec =
  describe "Typechecking after edits" $ do
    it "checks let annotations" $
      inWorkspace "annotations" [("one.dhall", "1\n"), ("main.dhall", "let a : Text = 1\nin a\n"), ("import.dhall", "let a : Text = ./one.dhall\nin a\n")] $ \_ -> do
        forM_ ["main.dhall", "import.dhall"] $ \file -> do
          docId <- openDoc file "dhall"
          diagnostics <- diagnosticsFor docId
          liftIO $ map _source diagnostics `shouldBe` [Just "Dhall.TypeCheck"]

    it "does not bind an outer shadow after a failed unannotated let" $
      inWorkspace "failed-shadow"
        [("main.dhall", "let x = 1\nlet x = 1 + \"oops\"\nlet y = x + 1\nin y\n")] $ \_ -> do
          docId <- openDoc "main.dhall" "dhall"
          diagnostics <- diagnosticsFor docId
          liftIO $ map _source diagnostics `shouldSatisfy` (elem (Just "Dhall.TypeCheck"))

    it "typechecks a binding that does not use a failed Code import" $
      inWorkspace "failed-code-import"
        [("main.dhall", "let x = ./missing.dhall\nlet y = 1 + True\nin y\n")] $ \_ -> do
          docId <- openDoc "main.dhall" "dhall"
          diagnostics <- diagnosticsFor docId
          liftIO $ do
            map _source diagnostics `shouldSatisfy` (elem (Just "Dhall.Import"))
            map _source diagnostics `shouldSatisfy` (elem (Just "Dhall.TypeCheck"))

    it "reports a later independent type error after an earlier binding fails" $
      inWorkspace "later-type-error"
        [("main.dhall", "let a = True + 1\nlet b = 1 + \"x\"\nin b\n")] $ \_ -> do
          docId <- openDoc "main.dhall" "dhall"
          diagnostics <- diagnosticsFor docId
          liftIO $
            length [ () | Diagnostic { _source = Just "Dhall.TypeCheck" } <- diagnostics ]
              `shouldBe` 2

    it "still checks a later binding whose inner name shadows a failed let" $
      inWorkspace "later-shadow"
        [("main.dhall", "let a = True + 1\nlet b = \\(a : Natural) -> a + \"x\"\nin b\n")] $ \_ -> do
          docId <- openDoc "main.dhall" "dhall"
          diagnostics <- diagnosticsFor docId
          liftIO $
            length [ () | Diagnostic { _source = Just "Dhall.TypeCheck" } <- diagnostics ]
              `shouldBe` 2

    it "rechecks later bindings when the first one changes type" $
      inWorkspace "first-binding" [("main.dhall", "let a = 1\nlet b = a + 1\nin b\n")] $ \_ -> do
        docId <- openDoc "main.dhall" "dhall"
        diagnosticsFor docId >>= liftIO . (`shouldBe` [])
        replaceDocument docId "let a = \"x\"\nlet b = a + 1\nin b\n"
        diagnostics <- diagnosticsFor docId
        liftIO $ map _source diagnostics `shouldBe` [Just "Dhall.TypeCheck"]

    it "rechecks an importer when a dependency is saved" $
      inWorkspace "saved-dependency" [("dep.dhall", "1\n"), ("main.dhall", "let a = ./dep.dhall\nlet b = a + 1\nin b\n")] $ \dir -> do
        docId <- openDoc "main.dhall" "dhall"
        diagnosticsFor docId >>= liftIO . (`shouldBe` [])
        depId <- openDoc "dep.dhall" "dhall"
        liftIO $ writeFile (dir </> "dep.dhall") "\"x\"\n"
        sendNotification LSP.SMethod_TextDocumentDidSave
          (DidSaveTextDocumentParams depId Nothing)
        diagnostics <- diagnosticsFor docId
        liftIO $ map _source diagnostics `shouldBe` [Just "Dhall.TypeCheck"]

    it "rechecks an as Bytes importer when the dependency is saved" $
      inWorkspace "saved-bytes" [("dep.dhall", "1\n"), ("same.dhall", "1\n"), ("main.dhall", "assert : ./dep.dhall as Bytes === ./same.dhall as Bytes\n")] $ \dir -> do
        docId <- openDoc "main.dhall" "dhall"
        diagnosticsFor docId >>= liftIO . (`shouldBe` [])
        depId <- openDoc "dep.dhall" "dhall"
        liftIO $ writeFile (dir </> "dep.dhall") "2\n"
        sendNotification LSP.SMethod_TextDocumentDidSave
          (DidSaveTextDocumentParams depId Nothing)
        diagnostics <- diagnosticsFor docId
        liftIO $ map _source diagnostics `shouldBe` [Just "Dhall.TypeCheck"]

    it "checks a later annotation against the arm that resolved" $
      inWorkspace "alt-annotation"
        [ ("main.dhall", "let a : Natural = ./missing.dhall ? 1\nlet b : Text = ./other.dhall ? \"ok\"\nin { a, b }\n")
        ] $ \_ -> do
          docId <- openDoc "main.dhall" "dhall"
          diagnostics <- diagnosticsFor docId
          liftIO $ diagnostics `shouldBe` []

    it "rechecks an importer when a previously missing preferred file appears" $
      inWorkspace "preferred-created"
        [ ("main.dhall", "let x : Natural = ./preferred.dhall ? 1\nin x\n")
        ] $ \dir -> do
          docId <- openDoc "main.dhall" "dhall"
          diagnosticsFor docId >>= liftIO . (`shouldBe` [])
          liftIO $ writeFile (dir </> "preferred.dhall") "\"x\"\n"
          prefId <- openDoc "preferred.dhall" "dhall"
          sendNotification LSP.SMethod_TextDocumentDidSave
            (DidSaveTextDocumentParams prefId Nothing)
          diagnostics <- diagnosticsFor docId
          liftIO $ map _source diagnostics `shouldBe` [Just "Dhall.TypeCheck"]

    it "rechecks an importer when the target of a symlink changes" $
      inWorkspace "symlink-dep"
        [ ("real.dhall", "1\n")
        , ("main.dhall", "let x : Natural = ./link.dhall\nin x\n")
        ] $ \dir -> do
          liftIO $ createFileLink "real.dhall" (dir </> "link.dhall")
          docId <- openDoc "main.dhall" "dhall"
          diagnosticsFor docId >>= liftIO . (`shouldBe` [])
          realId <- openDoc "real.dhall" "dhall"
          liftIO $ writeFile (dir </> "real.dhall") "\"x\"\n"
          sendNotification LSP.SMethod_TextDocumentDidSave
            (DidSaveTextDocumentParams realId Nothing)
          diagnostics <- diagnosticsFor docId
          liftIO $ map _source diagnostics `shouldBe` [Just "Dhall.TypeCheck"]

    it "rechecks open files when noRemote changes" $
      inWorkspace "no-remote" [("main.dhall", "https://example.invalid/package.dhall\n")] $ \_ -> do
        let disabled = any (T.isInfixOf "Remote imports are disabled" . _message)
        docId <- openDoc "main.dhall" "dhall"
        fetching <- diagnosticsFor docId
        liftIO $ fetching `shouldNotSatisfy` disabled
        -- The server asks the client for its "dhall" section.
        setConfigSection "dhall" $ Aeson.object
          ["vscode-dhall-lsp-server" Aeson..= Aeson.object ["noRemote" Aeson..= True]]
        rechecked <- diagnosticsFor docId
        liftIO $ rechecked `shouldSatisfy` disabled

importErrorSpec :: Spec
importErrorSpec =
  describe "Failed imports" $ do
    it "underlines the occurrence that failed when the same import appears twice" $
      inWorkspace "skipped-occurrence"
        [ ("main.dhall", "let a = ./mid.dhall ? 0\nlet b = ./mid.dhall\nin b\n")
        , ("mid.dhall", "./missing.dhall\n")
        ] $ \_ -> do
          docId <- openDoc "main.dhall" "dhall"
          diagnostics <- diagnosticsFor docId
          liftIO $
            [ line_
            | Diagnostic { _range = Range (Position line_ _) _, _source = Just "Dhall.Import" } <- diagnostics
            ]
              `shouldBe` [1]

    it "underlines the root import for a failure in a nested file" $
      inWorkspace "nested-failure"
        [ ("main.dhall", "{- root -}\nlet m = ./mid.dhall\nin m\n")
        , ("mid.dhall", "let a = 1\nlet b = ./missing.dhall\nin b\n")
        ] $ \_ -> do
          docId <- openDoc "main.dhall" "dhall"
          diagnostics <- diagnosticsFor docId
          liftIO $ case diagnostics of
            [Diagnostic { _range = Range (Position line_ _) _, _relatedInformation = Just [related] }] -> do
              line_ `shouldBe` 1
              let DiagnosticRelatedInformation (Location nested (Range (Position nestedLine _) _)) _ = related
              T.unpack (getUri nested) `shouldContain` "mid.dhall"
              nestedLine `shouldBe` 1
            _ ->
              expectationFailure ("unexpected diagnostics: " <> show diagnostics)

    it "locates a nested failure after a tab in the imported file" $
      inWorkspace "nested-tab"
        [ ("main.dhall", "let m = ./mid.dhall\nin m\n")
        , ("mid.dhall", "\t./missing.dhall\n")
        ] $ \_ -> do
          docId <- openDoc "main.dhall" "dhall"
          diagnostics <- diagnosticsFor docId
          liftIO $ case diagnostics of
            [Diagnostic { _relatedInformation = Just [related] }] -> do
              let DiagnosticRelatedInformation
                    (Location nested (Range (Position nestedLine nestedCol) _))
                    _ = related
              T.unpack (getUri nested) `shouldContain` "mid.dhall"
              nestedLine `shouldBe` 0
              nestedCol `shouldBe` 1
            _ ->
              expectationFailure ("unexpected diagnostics: " <> show diagnostics)

    it "does not recover a decoding failure with ?" $
      withWorkspace "alt-decode"
        [ ("main.dhall", "./binary.dhall as Text ? \"ok\"\n")
        ] $ \dir -> do
          withBinaryFile (dir </> "binary.dhall") WriteMode $ \handle_ ->
            hPutStr handle_ "\xff\xfe"
          runInDirectory dir $ do
            docId <- openDoc "main.dhall" "dhall"
            diagnostics <- diagnosticsFor docId
            liftIO $ diagnostics `shouldSatisfy` (not . null)

    it "reports a decoding failure alongside the other failures" $
      withWorkspace "decoding"
        [ ("main.dhall", "let a = ./binary.dhall as Text\nlet b = ./missing.dhall\nin { a, b }\n")
        ] $ \dir -> do
          withBinaryFile (dir </> "binary.dhall") WriteMode $ \handle_ ->
            hPutStr handle_ "\xff\xfe"
          runInDirectory dir $ do
            docId <- openDoc "main.dhall" "dhall"
            diagnostics <- diagnosticsFor docId
            liftIO $
              sort [ line_ | Diagnostic { _range = Range (Position line_ _) _ } <- diagnostics ]
                `shouldBe` [0, 1]

    it "still reads a file as Bytes after a Text decode of that file fails" $
      withWorkspace "text-then-bytes"
        [ ("main.dhall", "let t = ./binary.dhall as Text\nlet b = ./binary.dhall as Bytes\nin b\n")
        ] $ \dir -> do
          withBinaryFile (dir </> "binary.dhall") WriteMode $ \handle_ ->
            hPutStr handle_ "\xff\xfe"
          runInDirectory dir $ do
            docId <- openDoc "main.dhall" "dhall"
            diagnostics <- diagnosticsFor docId
            liftIO $
              [ line_
              | Diagnostic { _range = Range (Position line_ _) _, _source = Just "Dhall.Import" } <- diagnostics
              ]
                `shouldBe` [0]

    it "does not normalize or annotate a stand-in for a failed import" $
      inWorkspace "stand-in" [("main.dhall", "let a = ./nope.dhall as Text\nlet b = 1 + 1\nin a\n")] $ \_ -> do
        docId@(TextDocumentIdentifier uri_) <- openDoc "main.dhall" "dhall"
        _ <- diagnosticsFor docId
        original <- documentContents docId
        let select from to = Aeson.toJSON (Range from to)
        runCommand "dhall.server.normalize" [Aeson.toJSON uri_, select (Position 2 3) (Position 2 4)]
        normalizeRefusal <- nextShownMessage
        runCommand "dhall.server.annotateLet"
          [Aeson.toJSON (TextDocumentPositionParams docId (Position 0 4))]
        annotateRefusal <- nextShownMessage
        unchanged <- documentContents docId
        liftIO $ do
          normalizeRefusal `shouldSatisfy` T.isInfixOf "depends on an import that did not resolve"
          annotateRefusal `shouldSatisfy` T.isInfixOf "depends on an import that did not resolve"
          unchanged `shouldBe` original
        -- A selection that does not use the import still normalizes.
        normalized <- applyCommand docId Command
          { _title = "Normalize selection"
          , _command = "dhall.server.normalize"
          , _arguments = Just [Aeson.toJSON uri_, select (Position 1 8) (Position 1 13)]
          }
        liftIO $ normalized `shouldBe` "let a = ./nope.dhall as Text\nlet b = 2\nin a\n"

    it "keeps a shadowed index when an inner binder has no type" $
      inWorkspace "shadow-index"
        [ ("main.dhall", "let x = ./absent.dhall as Text\nlet x = \"real\"\nlet x = missing\nin x@1\n")
        ] $ \_ -> do
          docId@(TextDocumentIdentifier uri_) <- openDoc "main.dhall" "dhall"
          _ <- diagnosticsFor docId
          normalized <- applyCommand docId Command
            { _title = "Normalize selection"
            , _command = "dhall.server.normalize"
            , _arguments =
                Just
                    [ Aeson.toJSON uri_
                    , Aeson.toJSON (Range (Position 3 3) (Position 3 6))
                    ]
            }
          liftIO $
            normalized
              `shouldBe` "let x = ./absent.dhall as Text\nlet x = \"real\"\nlet x = missing\nin \"real\"\n"

    it "refuses to normalize an import alternative in a buffer that does not parse" $
      inWorkspace "incomplete-alt" [("main.dhall", "missing ? 1\n")] $ \_ -> do
        docId@(TextDocumentIdentifier uri_) <- openDoc "main.dhall" "dhall"
        _ <- diagnosticsFor docId
        replaceDocument docId "missing ? 1 $\n"
        _ <- diagnosticsFor docId
        original <- documentContents docId
        runCommand
          "dhall.server.normalize"
          [ Aeson.toJSON uri_
          , Aeson.toJSON (Range (Position 0 0) (Position 0 11))
          ]
        refusal <- nextShownMessage
        unchanged <- documentContents docId
        liftIO $ do
          refusal `shouldSatisfy` T.isInfixOf "import"
          unchanged `shouldBe` original

    it "refuses to normalize an import when the imports could not be loaded" $
      inWorkspace "unresolved-import" [("main.dhall", "./missing.dhall\n")] $ \_ -> do
        docId@(TextDocumentIdentifier uri_) <- openDoc "main.dhall" "dhall"
        _ <- diagnosticsFor docId
        original <- documentContents docId
        runCommand
          "dhall.server.normalize"
          [ Aeson.toJSON uri_
          , Aeson.toJSON (Range (Position 0 0) (Position 0 15))
          ]
        refusal <- nextShownMessage
        unchanged <- documentContents docId
        liftIO $ do
          refusal `shouldSatisfy` T.isInfixOf "import"
          unchanged `shouldBe` original

renameSpec :: Spec
renameSpec =
  describe "Rename" $ do
    let renaming source position_ newName expected =
          inWorkspace "rename" [("main.dhall", source)] $ \_ -> do
            docId <- openDoc "main.dhall" "dhall"
            _ <- diagnosticsFor docId
            rename docId position_ newName
            renamed <- documentContents docId
            liftIO $ renamed `shouldBe` expected
        refusing source position_ newName reason =
          inWorkspace "rename-refused" [("main.dhall", source)] $ \_ -> do
            docId <- openDoc "main.dhall" "dhall"
            _ <- diagnosticsFor docId
            -- 'rename' would consume the message while awaiting the response.
            _ <- sendRequest LSP.SMethod_TextDocumentRename RenameParams
              { _workDoneToken = Nothing
              , _textDocument = docId
              , _position = position_
              , _newName = T.pack newName
              }
            refusal <- nextShownMessage
            liftIO $ refusal `shouldSatisfy` T.isInfixOf reason

    it "adds an index where the new name would capture a use" $
      renaming "let x = 1\nlet y = 2\nin x + y\n" (Position 0 4) "y"
        "let y = 1\nlet y = 2\nin y@1 + y\n"
    it "adjusts uses of an outer binder that the new name would hide" $
      renaming "let x = 1\nlet y = 2\nin x\n" (Position 1 4) "x"
        "let x = 1\nlet x = 2\nin x@1\n"
    it "renames a forall binder and its uses" $
      renaming
        "let id : forall (a : Type) -> a -> a = \\(a : Type) -> \\(x : a) -> x\nin id\n"
        (Position 0 17) "t"
        "let id : forall (t : Type) -> t -> t = \\(a : Type) -> \\(x : a) -> x\nin id\n"
    it "keeps the field name of a punned record" $
      renaming "let a = 1\nin { a }\n" (Position 0 4) "b"
        "let b = 1\nin { a = b }\n"
    it "refuses a field name that is already taken" $
      refusing "{ a = 1, b = 2 }.a\n" (Position 0 2) "b"
        "would change what other names refer to"
    it "refuses a field that is also used where its record is unknown" $
      refusing "let r = { a = 1 }\nin { x = r.a, y = r with a = 2 }\n" (Position 0 10) "b"
        "record cannot be determined"
    it "refuses a field rename that would change a merge" $
      refusing "({ b = 2 } // { a = 1 }).b\n" (Position 0 16) "b"
        "would change what other names refer to"
    it "refuses a field rename that would disagree with a record type" $
      refusing "{ a = 1 } : { a : Natural }\n" (Position 0 2) "b"
        "would change what other names refer to"
    it "renames a dashed label in full" $
      renaming "let `foo--bar` = 1\nin `foo--bar`\n" (Position 0 5) "baz"
        "let baz = 1\nin baz\n"
    it "renames a use after a non-BMP character" $
      renaming "let x = \"\119070\"\nin x\n" (Position 0 4) "y"
        "let y = \"\119070\"\nin y\n"
    it "renames a binder after a tab" $
      renaming "\tlet x = 1\nin x\n" (Position 0 5) "y"
        "\tlet y = 1\nin y\n"

navigationSpec :: Spec
navigationSpec =
  describe "Navigation into imports" $ do
    let library = ("lib.dhall", "{ customFunction = 1 }\n")

    it "follows an imported field after a tab" $
      inWorkspace "tab-field" [library, ("main.dhall", "\tlet x = ./lib.dhall\nin x.customFunction\n")] $ \_ -> do
        docId <- openDoc "main.dhall" "dhall"
        _ <- diagnosticsFor docId
        locations <- definitionLocations docId (Position 1 5)
        liftIO $ case locations of
          [Location target _] -> T.unpack (getUri target) `shouldContain` "lib.dhall"
          _ -> expectationFailure ("unexpected locations: " <> show locations)

    it "follows a binding that shadows itself" $
      inWorkspace "self-shadow" [library, ("main.dhall", "let x = ./lib.dhall\nlet x = x\nin x.customFunction\n")] $ \_ -> do
        docId <- openDoc "main.dhall" "dhall"
        _ <- diagnosticsFor docId
        locations <- definitionLocations docId (Position 2 8)
        liftIO $ case locations of
          [Location target _] -> T.unpack (getUri target) `shouldContain` "lib.dhall"
          _ -> expectationFailure ("unexpected locations: " <> show locations)

    it "does not jump from a changed token after a syntax error" $
      inWorkspace "changed-token" [("main.dhall", "let x = 1\nin x\n")] $ \_ -> do
        docId <- openDoc "main.dhall" "dhall"
        _ <- diagnosticsFor docId
        replaceDocument docId "let x = 1\nin xlong $\n"
        _ <- diagnosticsFor docId
        locations <- definitionLocations docId (Position 1 3)
        liftIO $ locations `shouldBe` []

    it "does not follow an import that a lambda binder shadows" $
      inWorkspace "lambda-shadow" [library, ("main.dhall", "let x = ./lib.dhall\nin \\(x : { customFunction : Natural }) -> x.customFunction\n")] $ \_ -> do
        docId <- openDoc "main.dhall" "dhall"
        _ <- diagnosticsFor docId
        locations <- definitionLocations docId (Position 1 47)
        liftIO $
          [ target | Location target _ <- locations, "lib.dhall" `T.isSuffixOf` getUri target ]
            `shouldBe` []

    it "resolves a nested import against the file that wrote it" $
      inWorkspace "nested-origin"
        [ ("main.dhall", "let m = ./sub/mid.dhall\nin m.inner.field\n")
        , ("sub/mid.dhall", "{ inner = ./leaf.dhall }\n")
        , ("sub/leaf.dhall", "{ field = 1 }\n")
        , ("leaf.dhall", "{ field = 2 }\n")
        ] $ \_ -> do
          docId <- openDoc "main.dhall" "dhall"
          _ <- diagnosticsFor docId
          locations <- definitionLocations docId (Position 1 12)
          liftIO $ case locations of
            [Location target _] -> T.unpack (getUri target) `shouldContain` "sub/leaf.dhall"
            _ -> expectationFailure ("unexpected locations: " <> show locations)

    it "returns from a cyclic local re-export" $
      inWorkspace "self-cycle"
        [ ("main.dhall", "(./lib.dhall).field\n")
        , ("lib.dhall", "./lib.dhall\n")
        ] $ \_ -> do
          docId <- openDoc "main.dhall" "dhall"
          _ <- diagnosticsFor docId
          locations <- definitionLocations docId (Position 0 14)
          liftIO $ locations `shouldSatisfy` const True

    it "returns from a two-file import cycle" $
      inWorkspace "two-cycle"
        [ ("main.dhall", "(./a.dhall).field\n")
        , ("a.dhall", "./b.dhall\n")
        , ("b.dhall", "./a.dhall\n")
        ] $ \_ -> do
          docId <- openDoc "main.dhall" "dhall"
          _ <- diagnosticsFor docId
          locations <- definitionLocations docId (Position 0 13)
          liftIO $ locations `shouldSatisfy` const True

    it "opens the source loaded for a hashed import" $ do
      code <- semanticHash "{ field = 1 }"
      withWorkspace "hashed-source"
        [ ("value.dhall", "{ field = 1 }\n")
        , ("main.dhall", "(./value.dhall " <> T.unpack code <> ").field\n")
        ] $ \dir ->
        withCacheHome dir $
          runInDirectory dir $ do
            docId <- openDoc "main.dhall" "dhall"
            _ <- diagnosticsFor docId
            liftIO $ writeFile (dir </> "value.dhall") "{ field = 2 }\n"
            let fieldCol = T.length ("(./value.dhall " <> code <> ").")
            locations <- definitionLocations docId (Position 0 (fromIntegral fieldCol))
            liftIO $ case locations of
              [Location target _] ->
                T.unpack (getUri target) `shouldContain` "dhall-import:"
              _ ->
                expectationFailure ("unexpected locations: " <> show locations)

    it "moves positions past text added while the file does not parse" $
      inWorkspace "stale-positions" [("main.dhall", "let a = 1\nin a\n")] $ \_ -> do
        docId <- openDoc "main.dhall" "dhall"
        _ <- diagnosticsFor docId
        replaceDocument docId "(\nlet a = 1\nin a\n"
        _ <- diagnosticsFor docId
        locations <- definitionLocations docId (Position 2 3)
        liftIO $
          [ start | Location _ (Range start _) <- locations ] `shouldBe` [Position 1 4]

    it "moves document symbols past text added while the file does not parse" $
      inWorkspace "stale-symbols" [("main.dhall", "let a = 1\nin a\n")] $ \_ -> do
        docId <- openDoc "main.dhall" "dhall"
        _ <- diagnosticsFor docId
        replaceDocument docId "(\nlet a = 1\nin a\n"
        _ <- diagnosticsFor docId
        rsp <- request LSP.SMethod_TextDocumentDocumentSymbol DocumentSymbolParams
          { _workDoneToken = Nothing
          , _partialResultToken = Nothing
          , _textDocument = docId
          }
        let starts = case rsp ^. result of
              Right (InL infos) ->
                [ start
                | info <- infos
                , _name info == "a"
                , Location _ (Range start _) <- [_location info]
                ]
              _ ->
                []
        liftIO $ starts `shouldBe` [Position 1 4]

    it "moves semantic tokens past text added while the file does not parse" $
      inWorkspace "stale-tokens" [("main.dhall", "let a = 1\nin a\n")] $ \_ -> do
        docId <- openDoc "main.dhall" "dhall"
        _ <- diagnosticsFor docId
        replaceDocument docId "(\nlet a = 1\nin a\n"
        _ <- diagnosticsFor docId
        rsp <- request LSP.SMethod_TextDocumentSemanticTokensFull SemanticTokensParams
          { _workDoneToken = Nothing
          , _partialResultToken = Nothing
          , _textDocument = docId
          }
        let encoded = case rsp ^. result of
              Right (InL SemanticTokens { _data_ = tokens }) -> tokens
              _ -> []
            tokenLines = decodeTokenLines (map fromIntegral encoded)
        liftIO $ do
          encoded `shouldSatisfy` (not . null)
          tokenLines `shouldSatisfy` all (>= 1)

    it "follows a field whose imported value is a projection" $
      inWorkspace "imported-projection"
        [ ( "lib.dhall"
          , "let r =\n      { inner =\n          { field = 1\n          }\n      }\nin  { outer = r.inner }\n"
          )
        , ("main.dhall", "(./lib.dhall).outer.field\n")
        ] $ \_ -> do
          docId <- openDoc "main.dhall" "dhall"
          _ <- diagnosticsFor docId
          locations <- definitionLocations docId (Position 0 22)
          liftIO $ case locations of
            [Location target (Range (Position line _) _)] -> do
              T.unpack (getUri target) `shouldContain` "lib.dhall"
              line `shouldBe` 2
            _ -> expectationFailure ("unexpected locations: " <> show locations)

    it "follows a field inside an imported lambda" $
      inWorkspace "imported-lambda"
        [ ("lib.dhall", "\\(_ : Bool) ->\n  { field = 1 }\n")
        , ("main.dhall", "(./lib.dhall).field\n")
        ] $ \_ -> do
          docId <- openDoc "main.dhall" "dhall"
          _ <- diagnosticsFor docId
          locations <- definitionLocations docId (Position 0 15)
          liftIO $ case locations of
            [Location target (Range (Position line _) _)] -> do
              T.unpack (getUri target) `shouldContain` "lib.dhall"
              line `shouldBe` 1
            _ -> expectationFailure ("unexpected locations: " <> show locations)

-- | Absolute lines of semantic tokens encoded as LSP deltas.
decodeTokenLines :: [Int] -> [Int]
decodeTokenLines = go 0
  where
    go _ [] = []
    go line (deltaLine : _ : _ : _ : _ : rest) =
      let line' = line + deltaLine
      in line' : go line' rest
    go _ _ = []

hashSpec :: Spec
hashSpec =
  describe "Hashed imports" $ do
    let withHashed name hashed session = do
          code <- semanticHash hashed
          withWorkspace name
            [ ("value.dhall", "1\n")
            , ("main.dhall", "./value.dhall " <> T.unpack code <> "\n")
            ] $ \dir ->
              withCacheHome dir $
                runInDirectory dir $ do
                  docId <- openDoc "main.dhall" "dhall"
                  _ <- diagnosticsFor docId
                  session docId
        checkHash docId = do
          runCommand "dhall.server.checkImportHash" [Aeson.toJSON (startOfDocument docId)]
          nextShownMessage
        originalSource (TextDocumentIdentifier uri_) = do
          runCommand "dhall.server.showOriginalSource" [Aeson.toJSON uri_]
          opening <- skipManyTill anyMessage (message LSP.SMethod_WindowShowDocument)
          let ShowDocumentParams shown _ _ _ = opening ^. LSP.Lens.params
          liftIO $ readFile (fromJust (uriToFilePath shown))

    it "reports a matching hash" $
      withHashed "hash-match" "1" $ \docId -> do
        result_ <- checkHash docId
        liftIO $ result_ `shouldBe` "Import hash matches."

    it "reports a mismatched hash" $
      withHashed "hash-mismatch" "2" $ \docId -> do
        result_ <- checkHash docId
        liftIO $ result_ `shouldSatisfy` T.isPrefixOf "Import hash does not match."

    it "shows the source of an import and says it was verified" $
      withHashed "original-verified" "1" $ \docId -> do
        shown <- originalSource docId
        liftIO $ do
          shown `shouldStartWith` "-- Original source, verified"
          lines shown `shouldContain` ["1"]

    it "says when the source does not match the hash" $
      withHashed "original-mismatch" "2" $ \docId -> do
        shown <- originalSource docId
        liftIO $ shown `shouldStartWith` "-- Source as fetched now, which does NOT match"

    it "shows fetched text when a nested import fails" $
      withWorkspace "original-nested"
        [ ("child.dhall", "./missing.dhall\n")
        , ("main.dhall", "./child.dhall sha256:0000000000000000000000000000000000000000000000000000000000000000\n")
        ] $ \dir ->
          withCacheHome dir $
            runInDirectory dir $ do
              docId <- openDoc "main.dhall" "dhall"
              _ <- diagnosticsFor docId
              shown <- originalSource docId
              liftIO $ do
                shown `shouldContain` "./missing.dhall"
                shown `shouldContain` "fetched"

cacheReuseSpec :: Spec
cacheReuseSpec =
  describe "Dhall.LSP.Backend.Dhall.loadCollected" $ do
    it "restores the previous import maps on the next collected load" $ do
      tmp <- getTemporaryDirectory
      let dir = tmp </> "dhall-lsp-collected-cache"
      removePathForcibly dir
      createDirectoryIfMissing True dir
      writeFile (dir </> "child.dhall") "1\n"
      parsed <-
        case Backend.parse HappyParser "./child.dhall\n" of
          Right expr ->
            return expr
          Left _ -> do
            expectationFailure "failed to parse ./child.dhall"
            error "failed to parse ./child.dhall"
      let fileId = Backend.fileIdentifierFromFilePath (dir </> "parent.dhall")
      logsRef <- newIORef []
      negative <- newIORef mempty
      let settings =
            set Dhall.reportLog (\_ msg -> modifyIORef' logsRef (msg :))
              . set Dhall.logFlags
                  (Dhall.defaultLogFlags { Dhall._logImport = True })
              $ Dhall.defaultEvaluateSettings
      first <-
        Backend.loadCollected
          settings
          Import.AllowRemoteImports
          fileId
          parsed
          Backend.emptyCache
          negative
      firstLogs <- readIORef logsRef
      writeIORef logsRef []
      case first of
        Left _ ->
          expectationFailure "first collected load failed"
        Right (cache1, _, _, _) -> do
          Dhall.Map.size (Backend.cachedSemantics cache1) `shouldSatisfy` (> 0)
          second <-
            Backend.loadCollected
              settings
              Import.AllowRemoteImports
              fileId
              parsed
              cache1
              negative
          secondLogs <- readIORef logsRef
          case second of
            Left _ ->
              expectationFailure "second collected load failed"
            Right (cache2, _, _, _) -> do
              Dhall.Map.size (Backend.cachedSemantics cache2) `shouldSatisfy` (> 0)
              let resolving = T.isInfixOf "Resolving "
              length (filter resolving firstLogs)
                `shouldSatisfy` (> 0)
              length (filter resolving secondLogs)
                `shouldSatisfy` (== 0)
      removePathForcibly dir
    it "records a missing preferred import as a dependency" $ do
      tmp <- getTemporaryDirectory
      let dir = tmp </> "dhall-lsp-preferred-dep"
      removePathForcibly dir
      createDirectoryIfMissing True dir
      parsed <-
        case Backend.parse HappyParser "./preferred.dhall ? 1\n" of
          Right expr ->
            return expr
          Left _ -> do
            expectationFailure "failed to parse preferred alternative"
            error "failed to parse preferred alternative"
      let fileId = Backend.fileIdentifierFromFilePath (dir </> "parent.dhall")
      negative <- newIORef mempty
      loaded <-
        Backend.loadCollected
          Dhall.defaultEvaluateSettings
          Import.AllowRemoteImports
          fileId
          parsed
          Backend.emptyCache
          negative
      case loaded of
        Left _ ->
          expectationFailure "collected load of a recovered alternative failed"
        Right (cache, _, _, _) -> do
          deps <- Backend.localDependencies fileId cache []
          preferred <- Backend.canonicalLocalPath (dir </> "preferred.dhall")
          length (Backend.cacheAttempted cache) `shouldSatisfy` (> 0)
          Set.member preferred deps `shouldBe` True

    it "records a missing local import as attempted" $ do
      tmp <- getTemporaryDirectory
      let dir = tmp </> "dhall-lsp-attempted-missing"
      removePathForcibly dir
      createDirectoryIfMissing True dir
      parsed <-
        case Backend.parse HappyParser "./missing.dhall\n" of
          Right expr ->
            return expr
          Left _ -> do
            expectationFailure "failed to parse missing import"
            error "failed to parse missing import"
      let fileId = Backend.fileIdentifierFromFilePath (dir </> "parent.dhall")
      negative <- newIORef mempty
      loaded <-
        Backend.loadCollected
          Dhall.defaultEvaluateSettings
          Import.AllowRemoteImports
          fileId
          parsed
          Backend.emptyCache
          negative
      case loaded of
        Left _ ->
          expectationFailure "collected load of a missing import failed"
        Right (cache, _, _, _) ->
          length (Backend.cacheAttempted cache) `shouldSatisfy` (> 0)
      removePathForcibly dir

    it "records a successful local import as attempted" $ do
      tmp <- getTemporaryDirectory
      let dir = tmp </> "dhall-lsp-attempted-child"
      removePathForcibly dir
      createDirectoryIfMissing True dir
      writeFile (dir </> "child.dhall") "1\n"
      parsed <-
        case Backend.parse HappyParser "./child.dhall\n" of
          Right expr ->
            return expr
          Left _ -> do
            expectationFailure "failed to parse child import"
            error "failed to parse child import"
      let fileId = Backend.fileIdentifierFromFilePath (dir </> "parent.dhall")
      negative <- newIORef mempty
      loaded <-
        Backend.loadCollected
          Dhall.defaultEvaluateSettings
          Import.AllowRemoteImports
          fileId
          parsed
          Backend.emptyCache
          negative
      case loaded of
        Left _ ->
          expectationFailure "collected load of a local import failed"
        Right (cache, _, _, _) ->
          length (Backend.cacheAttempted cache) `shouldSatisfy` (> 0)
      removePathForcibly dir
      removePathForcibly dir

    it "reloads a hashed child after that file changes when verification is off" $ do
      tmp <- getTemporaryDirectory
      let dir = tmp </> "dhall-lsp-unverified-hashed-child"
      removePathForcibly dir
      createDirectoryIfMissing True dir
      writeFile (dir </> "child.dhall") "1\n"
      childNF <- Dhall.inputExpr "1"
      let hashCode =
            Import.hashExpressionToCode
              (Dhall.Core.alphaNormalize (Dhall.Core.denote childNF))
      parsed <-
        case Backend.parse
          HappyParser
          ("./child.dhall " <> hashCode <> "\n") of
          Right expr ->
            return expr
          Left _ -> do
            expectationFailure "failed to parse hashed child import"
            error "failed to parse hashed child import"
      let parentId = Backend.fileIdentifierFromFilePath (dir </> "parent.dhall")
          childId = Backend.fileIdentifierFromFilePath (dir </> "child.dhall")
      negative <- newIORef mempty
      first <-
        Backend.loadCollected
          Dhall.defaultEvaluateSettings
          Import.AllowRemoteImports
          parentId
          parsed
          Backend.emptyCache
          negative
      case first of
        Left _ ->
          expectationFailure "first hashed collected load failed"
        Right (cache1, loaded1, _, _) -> do
          Dhall.Core.normalize loaded1
            `shouldBe` (Dhall.Core.NaturalLit 1 :: Dhall.Core.Expr Src Import.ImportHole)
          writeFile (dir </> "child.dhall") "\"hello\"\n"
          let cache2 = Backend.invalidate childId cache1
          second <-
            Backend.loadCollected
              Dhall.defaultEvaluateSettings
              Import.AllowRemoteImports
              parentId
              parsed
              cache2
              negative
          case second of
            Left _ ->
              expectationFailure "second hashed collected load failed"
            Right (_, loaded2, _, _) ->
              Dhall.Core.normalize loaded2
                `shouldBe` ( Dhall.Core.TextLit (Dhall.Core.Chunks [] "hello")
                              :: Dhall.Core.Expr Src Import.ImportHole
                           )
      removePathForcibly dir

-- | Send a command and read the document once its workspace edit is applied.
--
--   'executeCommand' does not wait, and waiting for the command response
--   deadlocks: the server is still inside the command when it asks the client
--   to apply the edit.
applyCommand :: TextDocumentIdentifier -> Command -> Session T.Text
applyCommand docId (Command { _command = command_, _arguments = arguments_ }) = do
    let args = Aeson.decode $ Aeson.encode $ fromJust arguments_
    _ <- sendRequest LSP.SMethod_WorkspaceExecuteCommand (ExecuteCommandParams Nothing command_ args)
    _ <- skipManyTill anyMessage (message LSP.SMethod_WorkspaceApplyEdit)
    documentContents docId

unfreezeSpec :: FilePath -> Spec
unfreezeSpec fixtureDir = describe "unfreeze" $ do
  it "puts back the text freeze changed" $
    runSessionWithConfig (defaultConfig { messageTimeout = 15 }) "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
      docId <- openDoc "Plain.dhall" "dhall"
      original <- documentContents docId
      let params = TextDocumentPositionParams
            { _textDocument = docId
            , _position = Position 0 0
            }
          freeze = Command
            { _title = "Freeze import"
            , _command = "dhall.server.freezeImport"
            , _arguments = Just [Aeson.toJSON params]
            }
          thaw = Command
            { _title = "Unfreeze import"
            , _command = "dhall.server.unfreezeImport"
            , _arguments = Just [Aeson.toJSON params]
            }
      frozen <- applyCommand docId freeze
      thawed <- applyCommand docId thaw
      liftIO $ do
        frozen `shouldNotBe` original
        thawed `shouldBe` original
  it "leaves a missing import hashed" $
    runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
      docId <- openDoc "Missing.dhall" "dhall"
      original <- documentContents docId
      let TextDocumentIdentifier uri_ = docId
          command_ = Command
            { _title = "Unfreeze all imports"
            , _command = "dhall.server.unfreezeAllImports"
            , _arguments = Just [Aeson.toJSON uri_]
            }
      executeCommand command_
      thawedAll <- documentContents docId
      liftIO $ thawedAll `shouldBe` original
  it "freezes an import when the selection starts before it" $
    runSessionWithConfig (defaultConfig { messageTimeout = 15 }) "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
      docId <- openDoc "Spaced.dhall" "dhall"
      -- The selection starts on the whitespace before the import.
      actions <- getCodeActions docId (Range (Position 0 7) (Position 0 20))
      let found =
            [ cmd
            | InR codeAction@CodeAction { _command = Just cmd } <- actions
            , actionTitle codeAction == "Freeze import"
            ]
      frozen <- applyCommand docId (head found)
      liftIO $ T.unpack frozen `shouldContain` "sha256:"
  it "offers Check import hash when the selection starts before a hashed import" $
    runSessionWithConfig (defaultConfig { messageTimeout = 15 }) "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
      docId <- openDoc "Spaced.dhall" "dhall"
      let aroundImport = Range (Position 0 7) (Position 0 20)
      freezeActions <- getCodeActions docId aroundImport
      let freezeCmd =
            [ cmd
            | InR codeAction@CodeAction { _command = Just cmd } <- freezeActions
            , actionTitle codeAction == "Freeze import"
            ]
      _ <- applyCommand docId (head freezeCmd)
      checkActions <- getCodeActions docId aroundImport
      liftIO $ do
        let titles = [ actionTitle codeAction | InR codeAction <- checkActions ]
        titles `shouldContain` ["Check import hash"]

annotateSpec :: FilePath -> Spec
annotateSpec fixtureDir = describe "annotate let" $ do
  it "annotates an unannotated let" $
    expectAnnotate fixtureDir "Unannotated.dhall" (Position 0 4)
      "let a : Natural = 2 in a\n"
  it "replaces an existing annotation" $
    expectAnnotate fixtureDir "Annotated.dhall" (Position 0 4)
      "let a : Natural = 2 in a\n"
  it "annotates a later binding in a multi-let block" $
    expectAnnotate fixtureDir "MultiLet.dhall" (Position 0 14)
      "let a = 2 let b : Text = \"x\" in a\n"
  it "does not annotate an out-of-scope indexed name from an earlier prefix" $
    inWorkspace "annotate-index" [("main.dhall", "let x = 1\nlet x = 2\nin x@1\n")] $ \_ -> do
      docId <- openDoc "main.dhall" "dhall"
      _ <- diagnosticsFor docId
      replaceDocument docId "let x = 1\nin x@1\n"
      _ <- diagnosticsFor docId
      original <- documentContents docId
      runCommand
        "dhall.server.annotateLet"
        [Aeson.toJSON (TextDocumentPositionParams docId (Position 1 3))]
      _ <- nextShownMessage
      unchanged <- documentContents docId
      liftIO $ unchanged `shouldBe` original

expectAnnotate :: FilePath -> FilePath -> Position -> T.Text -> IO ()
expectAnnotate fixtureDir file pos expected =
  runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
    docId <- openDoc file "dhall"
    let params = TextDocumentPositionParams
          { _textDocument = docId
          , _position = pos
          }
        annotate = Command
          { _title = "Annotate let binding with type"
          , _command = "dhall.server.annotateLet"
          , _arguments = Just [Aeson.toJSON params]
          }
    annotated <- applyCommand docId annotate
    liftIO $ annotated `shouldBe` expected

normalizeSpec :: FilePath -> Spec
normalizeSpec fixtureDir = describe "normalize selection" $ do
  it "normalizes with the enclosing let bindings" $
    expectNormalize fixtureDir "Scoped.dhall" (Range (Position 0 13) (Position 0 18))
      "let a = 2 in 3\n"
  it "falls back to the plain selection when the document does not typecheck" $
    expectNormalize fixtureDir "TypeError.dhall" (Range (Position 0 19) (Position 0 24))
      "let x = \"s\" + 1 in 2\n"
  it "keeps a variable beginning with let unparenthesized" $
    expectNormalize fixtureDir "LetPrefix.dhall" (Range (Position 0 22) (Position 0 32))
      "λ(letter : Natural) → letter\n"
  it "leaves a scoped selection unevaluated until normalization" $ do
    parsedImport <-
      either (fail . show) return
        (exprFromText "(test)" "let a = 2 in a + 1\n")
    parsed <- Import.assertNoImports parsedImport
    case scopedNormalize "let a = 2 in a + 1\n" (0, 13) "a + 1" parsed of
      Nothing ->
        expectationFailure "scoped selection was not found"
      Just (_, found) ->
        T.unpack (Dhall.Core.pretty found) `shouldContain` "a + 1"
  it "normalizes a scoped selection when CSE is disabled" $
    let settingsVal = Aeson.object
          [ "vscode-dhall-lsp-server" Aeson..= Aeson.object
              [ "cseEnabled" Aeson..= False ]
          ]
        settingsObj = case settingsVal of
          Aeson.Object obj -> obj
          _ -> mempty
        cfg = defaultConfig
#if MIN_VERSION_lsp_test(0,17,0)
          { lspConfig = settingsObj
          }
#else
          { lspConfig = Just settingsVal
          }
#endif
    in runSessionWithConfig cfg "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
      docId <- openDoc "Scoped.dhall" "dhall"
      let TextDocumentIdentifier uri_ = docId
          normalize = Command
            { _title = "Normalize selection"
            , _command = "dhall.server.normalize"
            , _arguments =
                Just
                    [ Aeson.toJSON uri_
                    , Aeson.toJSON (Range (Position 0 13) (Position 0 18))
                    ]
            }
      normalized <- applyCommand docId normalize
      liftIO $ normalized `shouldBe` "let a = 2 in 3\n"
  it "normalizes a second file after reusing a cached child" $
    runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
      _ <- openDoc "FirstImport.dhall" "dhall"
      _ <- waitForDiagnostics
      docId <- openDoc "SecondImport.dhall" "dhall"
      _ <- waitForDiagnostics
      let TextDocumentIdentifier uri_ = docId
          normalize = Command
            { _title = "Normalize selection"
            , _command = "dhall.server.normalize"
            , _arguments =
                Just
                    [ Aeson.toJSON uri_
                    , Aeson.toJSON (Range (Position 0 0) (Position 0 21))
                    ]
            }
      normalized <- applyCommand docId normalize
      liftIO $ normalized `shouldBe` "{ c = 2 }\n"
  it "parenthesizes a CSE let spliced into an argument" $
    runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
      docId <- openDoc "Argument.dhall" "dhall"
      original <- documentContents docId
      let TextDocumentIdentifier uri_ = docId
          start = T.length "List/length Text "
          end = T.length (T.dropWhileEnd (== '\n') original)
          normalize = Command
            { _title = "Normalize selection"
            , _command = "dhall.server.normalize"
            , _arguments =
                Just
                    [ Aeson.toJSON uri_
                    , Aeson.toJSON (Range (Position 0 (fromIntegral start)) (Position 0 (fromIntegral end)))
                    ]
            }
      normalized <- applyCommand docId normalize
      liftIO $ do
        parsed <- try (Dhall.inputExpr normalized) :: IO (Either SomeException (Expr Src Void))
        case parsed of
          Left err ->
            expectationFailure
              ("normalized argument did not parse:\n" <> T.unpack normalized <> "\n" <> show err)
          Right _ -> do
            T.isInfixOf "List/length Text" normalized `shouldBe` True
            T.isInfixOf "(let " normalized `shouldBe` True
  it "does not let a CSE binding capture a name after the selection" $
    runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
      docId <- openDoc "Capture.dhall" "dhall"
      original <- documentContents docId
      let TextDocumentIdentifier uri_ = docId
          selected = "[ \"abcdefghijklmnopqrstuvwxyz\", \"abcdefghijklmnopqrstuvwxyz\" ]"
          start = T.length "let _1 = \"tail\" in "
          end = start + T.length selected
          normalize = Command
            { _title = "Normalize selection"
            , _command = "dhall.server.normalize"
            , _arguments =
                Just
                    [ Aeson.toJSON uri_
                    , Aeson.toJSON (Range (Position 0 (fromIntegral start)) (Position 0 (fromIntegral end)))
                    ]
            }
      normalized <- applyCommand docId normalize
      liftIO $ do
        before <- Dhall.inputExpr original
        after <- Dhall.inputExpr normalized
        after `shouldBe` before
        T.isInfixOf "(let " normalized `shouldBe` True
  it "applies a parenthesized CSE let when the buffer already fails to parse" $
    runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
      docId <- openDoc "ParseError.dhall" "dhall"
      original <- documentContents docId
      let TextDocumentIdentifier uri_ = docId
          selected = "[ \"abcdefghijklmnopqrstuvwxyz\", \"abcdefghijklmnopqrstuvwxyz\" ]"
          start = 0 :: Int
          end = T.length selected
          normalize = Command
            { _title = "Normalize selection"
            , _command = "dhall.server.normalize"
            , _arguments =
                Just
                    [ Aeson.toJSON uri_
                    , Aeson.toJSON (Range (Position 0 (fromIntegral start)) (Position 0 (fromIntegral end)))
                    ]
            }
      normalized <- applyCommand docId normalize
      liftIO $ do
        T.isInfixOf "(let " normalized `shouldBe` True
        T.isInfixOf " +" normalized `shouldBe` True
        original `shouldNotBe` normalized
  it "refuses a CSE let when the parenthesized splice cannot parse" $
    runSessionWithConfig (defaultConfig { ignoreLogNotifications = False, messageTimeout = 5 })
        "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
      docId <- openDoc "LetChain.dhall" "dhall"
      original <- documentContents docId
      let TextDocumentIdentifier uri_ = docId
          start = T.length "let x = 1 "
          end = T.length (T.dropWhileEnd (== '\n') original)
          range = Range (Position 0 (fromIntegral start)) (Position 0 (fromIntegral end))
      -- Only the unparenthesized replacement can continue the outer let chain.
      _ <- sendRequest LSP.SMethod_WorkspaceExecuteCommand
            (ExecuteCommandParams Nothing "dhall.server.normalize"
                (Just [Aeson.toJSON uri_, Aeson.toJSON range]))
      warning <- skipManyTill anyMessage $
        (do notification <- message LSP.SMethod_WindowShowMessage
            let ShowMessageParams _ text = notification ^. LSP.Lens.params
            return (Just text))
        <|> (Nothing <$ message LSP.SMethod_WorkspaceApplyEdit)
      refused <- documentContents docId
      liftIO $ do
        warning `shouldBe` Just "The normalized selection would not parse in context; the edit was refused."
        refused `shouldBe` original
  it "counts parentheses added around a CSE let against the output cap" $
    runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
      docId <- openDoc "Argument.dhall" "dhall"
      original <- documentContents docId
      let TextDocumentIdentifier uri_ = docId
          start = T.length "List/length Text "
          end = T.length (T.dropWhileEnd (== '\n') original)
          expected = "(let _1 = \"ababababababababababababababab\" in [ _1, _1 ])"
          rangeJson =
            Aeson.toJSON (Range (Position 0 (fromIntegral start)) (Position 0 (fromIntegral end)))
          normalize budget = Command
            { _title = "Normalize selection"
            , _command = "dhall.server.normalize"
            , _arguments =
                Just
                    [ Aeson.toJSON uri_
                    , rangeJson
                    , Aeson.toJSON (budget :: Int)
                    ]
            }
      -- The command response arrives after the refusal message, so waiting
      -- for that response is enough to see whether the document changed.
      _ <- sendRequest LSP.SMethod_WorkspaceExecuteCommand
            (ExecuteCommandParams
                Nothing
                "dhall.server.normalize"
                (Just [Aeson.toJSON uri_, rangeJson, Aeson.toJSON (T.length expected - 1)]))
      refused <- documentContents docId
      liftIO $ refused `shouldBe` original
      normalized <- applyCommand docId (normalize (T.length expected))
      liftIO $ T.strip normalized `shouldBe` ("List/length Text " <> expected)
  it "normalizes a second file after the first file's import is invalidated" $
    runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
      firstId <- openDoc "FirstImport.dhall" "dhall"
      _ <- waitForDiagnostics
      _ <- openDoc "SecondImport.dhall" "dhall"
      _ <- waitForDiagnostics
      let replacement =
#if MIN_VERSION_lsp_types(2,2,0)
                TextDocumentContentChangeEvent
                    (InR (TextDocumentContentChangeWholeDocument "1\n"))
#else
                TextDocumentContentChangeEvent (InR (#text .== "1\n"))
#endif
      changeDoc firstId [replacement]
      _ <- waitForDiagnostics
      docId <- openDoc "SecondImport.dhall" "dhall"
      _ <- waitForDiagnostics
      let TextDocumentIdentifier uri_ = docId
          normalize = Command
            { _title = "Normalize selection"
            , _command = "dhall.server.normalize"
            , _arguments =
                Just
                    [ Aeson.toJSON uri_
                    , Aeson.toJSON (Range (Position 0 0) (Position 0 21))
                    ]
            }
      normalized <- applyCommand docId normalize
      liftIO $ normalized `shouldBe` "{ c = 2 }\n"

expectNormalize :: FilePath -> FilePath -> Range -> T.Text -> IO ()
expectNormalize fixtureDir file selection expected =
  runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
    docId <- openDoc file "dhall"
    let TextDocumentIdentifier uri_ = docId
        normalize = Command
          { _title = "Normalize selection"
          , _command = "dhall.server.normalize"
          , _arguments = Just [Aeson.toJSON uri_, Aeson.toJSON selection]
          }
    normalized <- applyCommand docId normalize
    liftIO $ normalized `shouldBe` expected

organizeSpec :: FilePath -> Spec
organizeSpec fixtureDir = describe "organize imports" $ do
  it "sorts import bindings by name" $
    expectOrganize fixtureDir "Reorder.dhall"
      "-- Imports.\nlet a = ./a.dhall\nlet b = ./b.dhall\nin\n{ a, b }\n"
  it "drops an unused import binding" $
    expectOrganize fixtureDir "Unused.dhall"
      "-- Imports.\nlet a = ./a.dhall\nin\na\n"
  it "hoists nested import lets past local lets" $
    expectOrganize fixtureDir "Nested.dhall"
      "-- Imports.\nlet x = ./x.dhall\nlet y = ./y.dhall\nin\nlet a = 2\nin\nlet b = 3\nin { x, a, y, b }\n"
  it "hoists imports interleaved with locals in one multi-let" $
    expectOrganize fixtureDir "Interleaved.dhall"
      "-- Imports.\nlet x = ./x.dhall\nlet y = ./y.dhall\nin\nlet a = 2\nlet b = 3\nin { x, a, y, b }\n"
  it "leaves a non-bare import in place" $
    expectOrganize fixtureDir "NotBare.dhall"
      "-- Imports.\nlet y = ./b.dhall\nin\nlet x = 1 + ./a.dhall\nin { x, y }\n"
  it "keeps existing file-header comments above the imports banner" $
    expectOrganize fixtureDir "Header.dhall"
      "-- Copyright 2026.\n-- SPDX-License-Identifier: BSD-3-Clause\n-- Imports.\nlet a = ./a.dhall\nlet b = ./b.dhall\nin\n{ a, b }\n"
  it "keeps a file-header block comment above the imports banner" $
    expectOrganize fixtureDir "BlockHeader.dhall"
      "{-|\n    Module docs\n-}\n-- Imports.\nlet a = ./a.dhall\nin\na\n"
  it "refuses a repeated import name" $
    runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
      docId <- openDoc "Duplicate.dhall" "dhall"
      actions <- getCodeActions docId (Range (Position 0 0) (Position 3 0))
      liftIO $ do
        let found = [ codeAction | InR codeAction <- actions, actionTitle codeAction == "Organize imports" ]
        found `shouldSatisfy` (not . null)
        _disabled (head found) `shouldSatisfy` isJust
        _edit (head found) `shouldBe` Nothing
  it "refuses when a remaining binder would capture the import" $
    runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
      docId <- openDoc "Shadow.dhall" "dhall"
      actions <- getCodeActions docId (Range (Position 0 0) (Position 2 0))
      liftIO $ do
        let found = [ codeAction | InR codeAction <- actions, actionTitle codeAction == "Organize imports" ]
        found `shouldSatisfy` (not . null)
        _disabled (head found) `shouldSatisfy` isJust
        _edit (head found) `shouldBe` Nothing
  it "refuses when imports are already organized with a banner" $
    runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
      docId <- openDoc "Already.dhall" "dhall"
      actions <- getCodeActions docId (Range (Position 0 0) (Position 4 0))
      liftIO $ do
        let found = [ codeAction | InR codeAction <- actions, actionTitle codeAction == "Organize imports" ]
        found `shouldSatisfy` (not . null)
        _disabled (head found) `shouldSatisfy` isJust
        _edit (head found) `shouldBe` Nothing
  it "refuses when a file-header comment already precedes an organized banner" $
    runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
      docId <- openDoc "AlreadyHeader.dhall" "dhall"
      actions <- getCodeActions docId (Range (Position 0 0) (Position 6 0))
      liftIO $ do
        let found = [ codeAction | InR codeAction <- actions, actionTitle codeAction == "Organize imports" ]
        found `shouldSatisfy` (not . null)
        _disabled (head found) `shouldSatisfy` isJust
        _edit (head found) `shouldBe` Nothing
  it "is offered for a cursor outside the import block" $
    runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
      docId <- openDoc "Reorder.dhall" "dhall"
      -- The cursor is in the body, past the last import binding.
      actions <- getCodeActions docId (Range (Position 2 3) (Position 2 3))
      liftIO $ do
          let found = [ codeAction | InR codeAction <- actions, actionTitle codeAction == "Organize imports" ]
              kinds =
                [ k
                | CodeAction { _kind = Just k } <- found
                ]
          found `shouldSatisfy` (not . null)
          kinds `shouldContain` [CodeActionKind_QuickFix]
          kinds `shouldContain` [CodeActionKind_SourceOrganizeImports]
          _disabled (head found) `shouldBe` Nothing

expectOrganize :: FilePath -> FilePath -> T.Text -> IO ()
expectOrganize fixtureDir file expected =
  runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
    docId <- openDoc file "dhall"
    actions <- getCodeActions docId (Range (Position 0 0) (Position 5 0))
    liftIO $ do
      let found = [ codeAction | InR codeAction <- actions, actionTitle codeAction == "Organize imports" ]
          action = head found
          edits = maybe [] concat (fmap Map.elems (_edit action >>= _changes))
      map _newText edits `shouldBe` [expected]

inlineSpec :: FilePath -> Spec
inlineSpec fixtureDir = describe "inline let" $ do
  it "inlines a binding" $
    expectTitle fixtureDir "Simple.dhall" (Position 0 4) "Inline let" "1\n"
  it "inlines a use nested in another let" $
    expectTitle fixtureDir "Nested.dhall" (Position 0 4) "Inline let" "let y = 1 in y\n"
  it "refuses when a binder would capture a name" $
    expectDisabled fixtureDir "Capture.dhall" (Position 1 4)
      "Inline let: Inlining would capture a variable."
  it "refuses a use of name@n" $
    expectDisabled fixtureDir "Indexed.dhall" (Position 1 4)
      "Inline let: The body uses a variable of the form name@n."
  it "refuses a binding that contains assert" $
    expectDisabled fixtureDir "Assert.dhall" (Position 0 4)
      "Inline let: The binding contains an assert."
  it "is offered when the selection ends on the binder name" $
    runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
      docId <- openDoc "Simple.dhall" "dhall"
      -- The selection covers "let " and ends exactly where the name starts.
      actions <- getCodeActions docId (Range (Position 0 0) (Position 0 4))
      liftIO $ do
        let found = [ codeAction | InR codeAction <- actions, actionTitle codeAction == "Inline let" ]
            kinds =
              [ k
              | CodeAction { _kind = Just k } <- found
              ]
            edits = maybe [] concat (fmap Map.elems (_edit (head found) >>= _changes))
        found `shouldSatisfy` (not . null)
        kinds `shouldContain` [CodeActionKind_QuickFix]
        kinds `shouldContain` [CodeActionKind_RefactorInline]
        map _newText edits `shouldBe` ["1\n"]

expectTitle :: FilePath -> FilePath -> Position -> T.Text -> T.Text -> IO ()
expectTitle fixtureDir file pos title_ expected =
  runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
    docId <- openDoc file "dhall"
    actions <- getCodeActions docId (Range pos pos)
    liftIO $ do
      let found = [ codeAction | InR codeAction <- actions, actionTitle codeAction == title_ ]
          action = head found
          edits = maybe [] concat (fmap Map.elems (_edit action >>= _changes))
      map _newText edits `shouldBe` [expected]

expectDisabled :: FilePath -> FilePath -> Position -> T.Text -> IO ()
expectDisabled fixtureDir file pos title_ =
  runSession "dhall-lsp-server" fullLatestClientCaps fixtureDir $ do
    docId <- openDoc file "dhall"
    actions <- getCodeActions docId (Range pos pos)
    liftIO $ do
      let found = [ codeAction | InR codeAction <- actions, actionTitle codeAction == title_ ]
      found `shouldSatisfy` (not . null)
      _disabled (head found) `shouldSatisfy` isJust
      _edit (head found) `shouldBe` Nothing

-- | Record fields of an imported value, and import failures met on the way.
definitionSpec :: FilePath -> Spec
definitionSpec dir =
  describe "Dhall.Definition" $ do
    it "opens a field defined in an import" $
      runSession "dhall-lsp-server" fullLatestClientCaps dir $ do
        docId <- openDoc "use.dhall" "dhall"
        _ <- waitForDiagnostics
        defs <- getDefinitions docId (Position 2 8)
        liftIO $ case defs of
          InL (Definition (InL (Location uri (Range (Position line _) _)))) -> do
            T.unpack (getUri uri) `shouldContain` "lib.dhall"
            line `shouldBe` 0
          _ ->
            expectationFailure "expected a location in the imported source"
    it "opens a non-file import through dhall-import" $ do
      setEnv "DHALL_LSP_TEST_LIB" "{ customFunction = 1 }"
      runSession "dhall-lsp-server" fullLatestClientCaps dir $ do
        docId <- openDoc "env-use.dhall" "dhall"
        _ <- waitForDiagnostics
        defs <- getDefinitions docId (Position 2 8)
        liftIO $ case defs of
          InL (Definition (InL (Location uri _))) ->
            T.unpack (getUri uri) `shouldContain` "dhall-import:"
          _ ->
            expectationFailure "expected a dhall-import location"
    it "reports a missing import when a later file inlines that placeholder" $
      runSession "dhall-lsp-server" fullLatestClientCaps dir $ do
        _ <- openDoc "placeholder-use.dhall" "dhall"
        diags <- waitForDiagnostics
        liftIO $
          any
            (\diag -> "no-such-placeholder-file" `T.isInfixOf` _message diag)
            diags
            `shouldBe` True
    it "analyses a mirror from the import it came from" $ do
      setEnv "DHALL_LSP_TEST_LIB" "./lib.dhall"
      runSession "dhall-lsp-server" fullLatestClientCaps dir $ do
        docId <- openDoc "env-use.dhall" "dhall"
        _ <- waitForDiagnostics
        defs <- getDefinitions docId (Position 2 8)
        uri <- liftIO $ case defs of
          InL (Definition (InL (Location uri _))) -> do
            T.unpack (getUri uri) `shouldContain` "dhall-import:"
            return uri
          _ -> do
            expectationFailure "expected a dhall-import location"
            fail "no location"
        let _textDocument = TextDocumentItem
              { _uri = uri
              , _languageId = "dhall"
              , _version = 1 :: Int32
              , _text = "./lib.dhall\n"
              }
        sendNotification LSP.SMethod_TextDocumentDidOpen
            DidOpenTextDocumentParams { _textDocument = _textDocument }
        diags <- waitForDiagnostics
        liftIO $ diags `shouldBe` []
    it "keeps document links from the last successful parse" $
      runSession "dhall-lsp-server" fullLatestClientCaps dir $ do
        docId <- openDoc "GoodLinks.dhall" "dhall"
        _ <- waitForDiagnostics
        let replacement =
#if MIN_VERSION_lsp_types(2,2,0)
                TextDocumentContentChangeEvent
                    (InR (TextDocumentContentChangeWholeDocument
                        "let a = ./lib.dhall\n+1\nlet b = ./lib.dhall\nin a\n"))
#else
                TextDocumentContentChangeEvent (InR (#text .== "let a = ./lib.dhall\n+1\nlet b = ./lib.dhall\nin a\n"))
#endif
        changeDoc docId [replacement]
        rsp <- request LSP.SMethod_TextDocumentDocumentLink DocumentLinkParams
            { _workDoneToken = Nothing
            , _partialResultToken = Nothing
            , _textDocument = docId
            }
        let links = case rsp ^. result of
                Right (InL xs) -> xs
                _ -> []
            shown =
                [ T.pack (show target)
                | DocumentLink { _target = Just target } <- links
                ]
        liftIO $ do
            length links `shouldBe` 2
            shown `shouldSatisfy` all ("lib.dhall" `T.isInfixOf`)
            [ _range | DocumentLink { _range = _range } <- links ]
              `shouldBe` [ Range (Position 0 8) (Position 0 19)
                         , Range (Position 2 8) (Position 2 19)
                         ]

loggingSpec :: Spec
loggingSpec =
  describe "Logging" $ do
    it "logs import resolution and typechecking when opening a document" $
      runSessionWithConfig (defaultConfig { ignoreLogNotifications = False }) "dhall-lsp-server" fullLatestClientCaps (baseDir "definition") $ do
        _ <- openDoc "use.dhall" "dhall"
        logs <- collectLogsUntilDiagnostics
        liftIO $ do
          logs `shouldSatisfy` any ("[import] Resolving imports for " `T.isPrefixOf`)
          logs `shouldSatisfy` any ("[import] Resolving " `T.isPrefixOf`)
          logs `shouldSatisfy` any ("[typecheck] Typechecking " `T.isPrefixOf`)
    it "logs normalization when running dhall.server.normalize" $
      runSessionWithConfig (defaultConfig { ignoreLogNotifications = False }) "dhall-lsp-server" fullLatestClientCaps (baseDir "normalize") $ do
        docId <- openDoc "Scoped.dhall" "dhall"
        _ <- collectLogsUntilDiagnostics
        let TextDocumentIdentifier uri_ = docId
            selection = Range (Position 0 13) (Position 0 18)
            cmdArgs = Just [Aeson.toJSON uri_, Aeson.toJSON selection]
            args = Aeson.decode $ Aeson.encode $ fromJust cmdArgs
        _ <- sendRequest LSP.SMethod_WorkspaceExecuteCommand (ExecuteCommandParams Nothing "dhall.server.normalize" args)
        logs <- collectLogsUntilApplyEdit
        liftIO $
          logs `shouldSatisfy` any ("[NF] Normalizing selection in " `T.isPrefixOf`)
    it "respects logImport, logTypecheck, and logNF settings" $
      let settingsVal = Aeson.object
            [ "vscode-dhall-lsp-server" Aeson..= Aeson.object
                [ "logImport" Aeson..= False
                , "logTypecheck" Aeson..= False
                , "logNF" Aeson..= False
                ]
            ]
          settingsObj = case settingsVal of
            Aeson.Object obj -> obj
            _ -> mempty
          cfg = defaultConfig
            { ignoreLogNotifications = False
#if MIN_VERSION_lsp_test(0,17,0)
            , lspConfig = settingsObj
#else
            , lspConfig = Just settingsVal
#endif
            }
      in runSessionWithConfig cfg "dhall-lsp-server" fullLatestClientCaps (baseDir "definition") $ do
        _ <- openDoc "use.dhall" "dhall"
        logs <- collectLogsUntilDiagnostics
        liftIO $ do
          logs `shouldSatisfy` all (not . ("[import] " `T.isPrefixOf`))
          logs `shouldSatisfy` all (not . ("[typecheck] " `T.isPrefixOf`))
          logs `shouldSatisfy` all (not . ("[NF] " `T.isPrefixOf`))

collectLogsUntilDiagnostics :: Session [T.Text]
collectLogsUntilDiagnostics =
    (do _ <- message LSP.SMethod_TextDocumentPublishDiagnostics
        return []
    )
    <|> (do notif <- message LSP.SMethod_WindowLogMessage
            let LogMessageParams _ txt = notif ^. LSP.Lens.params
            rest <- collectLogsUntilDiagnostics
            return (txt : rest)
        )
    <|> (do _ <- anyMessage
            collectLogsUntilDiagnostics
        )

collectLogsUntilApplyEdit :: Session [T.Text]
collectLogsUntilApplyEdit =
    (do _ <- message LSP.SMethod_WorkspaceApplyEdit
        return []
    )
    <|> (do notif <- message LSP.SMethod_WindowLogMessage
            let LogMessageParams _ txt = notif ^. LSP.Lens.params
            rest <- collectLogsUntilApplyEdit
            return (txt : rest)
        )
    <|> (do _ <- anyMessage
            collectLogsUntilApplyEdit
        )
