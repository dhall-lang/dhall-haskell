{-# LANGUAGE CPP                   #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE ExplicitNamespaces    #-}
{-# LANGUAGE OverloadedLabels      #-}
{-# LANGUAGE OverloadedStrings     #-}

{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}

import Control.Applicative ((<|>))
import Control.Applicative.Combinators (skipManyTill)
import Control.Exception           (SomeException, try)
import Control.Lens                ((^.), set)
import Control.Monad.IO.Class      (liftIO)
import Data.Void                   (Void)
import Data.IORef                  (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Int                    (Int32)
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
    , ExecuteCommandParams (..)
    , DiagnosticSeverity (..)
    , DiagnosticTag (..)
    , DocumentLink (..)
    , DocumentLinkParams (..)
    , FoldingRange (..)
    , FoldingRangeParams (..)
    , Hover (..)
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
    ( ServerConfig (..)
    , parserImplementationFromConfig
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
    , getTemporaryDirectory
    , removePathForcibly
    )
import System.FilePath                   ((</>))
import Dhall.Pretty               (CharacterSet (..), ChooseCharacterSet (..))
import System.Environment          (setEnv)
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
          cacheReuse
        ]
    )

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
    case scopedNormalize (0, 13) "a + 1" parsed of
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
