{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TemplateHaskell #-}

module Dhall.LSP.State where

import Control.Concurrent.MVar           (MVar, modifyMVar, modifyMVar_, newMVar, readMVar)
import Control.Exception                 (SomeException)
import Control.Lens                     (use)
import Control.Lens.TH                  (makeLenses)
import Control.Monad.IO.Class           (MonadIO, liftIO)
import Control.Monad.State.Class        (MonadState)
import Control.Monad.Trans.Except       (ExceptT)
import Control.Monad.Trans.State.Strict (StateT)
import Data.Aeson
    ( FromJSON (..)
    , Value (..)
    , withObject
    , (.!=)
    , (.:?)
    )
import Data.Default                     (Default (def))
import Data.Dynamic                     (Dynamic)
import Data.Int                         (Int32)
import Data.IORef                       (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Map.Strict                  (Map)
import Data.Set                         (Set)
import Data.Text                        (Text)
import Data.Time.Clock                  (UTCTime)
import Data.Void                        (Void)
import Dhall.Core                       (Expr)
import Dhall.Import                     (Chained, ImportHole, ResolvedImportSource)
import Dhall.LSP.Backend.Dhall
    ( Cache
    , DhallError
    , FileIdentifier
    , emptyCache
    , identifierChained
    , invalidate
    , mergeCache
    , pathIdentifiers
    )
import Dhall.LSP.Backend.Prefix         (BindingKey)
import Dhall.Parser                     (ParserImplementation (..), Src)
import Dhall.Pretty                     (ChooseCharacterSet(..))
import Dhall.TypeCheck                  (TypingContext)
import Language.LSP.Server              (LanguageContextEnv, LspT)

import qualified Data.Map.Strict             as Map
import qualified Language.LSP.Protocol.Types as J

-- Inside a handler we have access to the ServerState. The exception layer
-- allows us to fail gracefully, displaying a message to the user via the
-- "ShowMessage" mechanism of the lsp standard.
type HandlerM =
    ExceptT (Severity, Text) (StateT ServerState (LspT ServerConfig IO))

data Severity = Error
              -- ^ Error displayed to the user.
              | Warning
              -- ^ Warning displayed to the user.
              | Info
              -- ^ Information displayed to the user.
              | Log
              -- ^ Log message, not displayed by default.

-- | How much of a normal form the server will render, in bytes.
--   16KiB fills a screen and leaves the rest unrendered.
defaultOutputBytes :: Int
defaultOutputBytes = 16 * 1024

data ServerConfig = ServerConfig
  { chosenCharacterSet :: ChooseCharacterSet
  , maxOutputSize :: Int
  , cseEnabled :: Bool
  , cseMinSize :: Int
  , noRemote :: Bool
  -- ^ When 'True', reject http and https imports used as code, as Text, or
  --   as Bytes, including integrity-checked cache hits. as Location, local
  --   files, and env imports are unchanged.  Changing it drops resolved
  --   imports and rechecks open files.
  , logImport :: Bool
  -- ^ Log import resolution progress to the LSP client output.
  , logTypecheck :: Bool
  -- ^ Log type-checking progress to the LSP client output.
  , logNF :: Bool
  -- ^ Log normalization progress to the LSP client output.
  , megaparsec :: Bool
  -- ^ When 'True', parse with the legacy Megaparsec parser instead of the
  --   Happy parser.  The Alex lexer is not used either.  Off by default.
  --   Read on each parse.  Changing it drops resolved imports and rechecks
  --   open files, so a result from the other parser is not reused.
  } deriving (Eq, Show)

instance Default ServerConfig where
  def = ServerConfig
    { chosenCharacterSet = AutoInferCharSet
    , maxOutputSize = defaultOutputBytes
    , cseEnabled = True
    , cseMinSize = 3
    , noRemote = False
    , logImport = True
    , logTypecheck = True
    , logNF = True
    , megaparsec = False
    }

-- We need to derive the FromJSON instance manually in order to provide defaults
-- for absent fields.  JSON null and a missing "vscode-dhall-lsp-server"
-- section both mean "no settings": use the defaults.
instance FromJSON ServerConfig where
  parseJSON Null = pure def
  parseJSON value = flip (withObject "settings") value $ \v -> do
    mSection <- v .:? "vscode-dhall-lsp-server"
    case mSection of
      Nothing -> pure def
      Just Null -> pure def
      Just section ->
        flip (withObject "vscode-dhall-lsp-server") section $ \o -> ServerConfig
          <$> o .:? "character-set" .!= AutoInferCharSet
          <*> o .:? "maxOutputSize" .!= defaultOutputBytes
          <*> o .:? "cseEnabled" .!= True
          <*> o .:? "cseMinSize" .!= 3
          <*> o .:? "noRemote" .!= False
          <*> o .:? "logImport" .!= True
          <*> o .:? "logTypecheck" .!= True
          <*> o .:? "logNF" .!= True
          <*> o .:? "megaparsec" .!= False

-- | Parser implementation selected by the current client configuration.
parserImplementationFromConfig :: ServerConfig -> ParserImplementation
parserImplementationFromConfig ServerConfig { megaparsec = useMegaparsec }
    | useMegaparsec = MegaparsecParser
    | otherwise = HappyParser

-- | The import cache shared by every analysis, and what has been dropped from
--   it.  An analysis works on a checkout; committing it must not bring back
--   anything invalidated in the meantime.
data SharedCache = SharedCache
  { sharedContents :: Cache
  , sharedRevision :: !Int
  -- ^ Counts invalidations and resets.
  , sharedResetAt :: !Int
  -- ^ Revision of the last reset.
  , sharedInvalidated :: Map Chained (Int, FileIdentifier)
  -- ^ Revision at which each file was last invalidated.
  }

-- | The cache as an analysis found it.
data CacheCheckout = CacheCheckout
  { checkoutRevision :: !Int
  , checkoutCache :: Cache
  }

emptySharedCache :: SharedCache
emptySharedCache = SharedCache emptyCache 0 0 Map.empty

checkoutShared :: SharedCache -> CacheCheckout
checkoutShared SharedCache{..} = CacheCheckout sharedRevision sharedContents

-- | Store the cache an analysis built from @checkout@.  It is discarded if the
--   cache was reset since.  Identities invalidated since the checkout are
--   stripped from the finishing cache before the merge, so a concurrent
--   reload of those files stays in the shared cache.
commitShared :: CacheCheckout -> Cache -> SharedCache -> SharedCache
commitShared CacheCheckout{..} cache' shared
  | sharedResetAt shared > checkoutRevision = shared
  | otherwise =
      shared
        { sharedContents =
            mergeCache
              ( foldr
                  invalidate
                  cache'
                  [ file
                  | (revision, file) <- Map.elems (sharedInvalidated shared)
                  , revision > checkoutRevision
                  ]
              )
              (sharedContents shared)
        , sharedRevision = sharedRevision shared + 1
        }

invalidateShared :: FileIdentifier -> SharedCache -> SharedCache
invalidateShared file shared =
  shared
    { sharedContents = invalidate file (sharedContents shared)
    , sharedRevision = revision
    , sharedInvalidated =
        Map.insert (identifierChained file) (revision, file) (sharedInvalidated shared)
    }
  where
    revision = sharedRevision shared + 1

-- | Drop every cached identity of @path@, including aliases that resolve to
--   the same file, and record those identities so a later commit cannot
--   restore them.  Retries if another writer changed the cache while the
--   aliases were being resolved.
invalidatePathShared :: FilePath -> IORef SharedCache -> IO ()
invalidatePathShared path ref = loop
  where
    loop = do
        shared <- readIORef ref
        ids <- pathIdentifiers path (sharedContents shared)
        retry <- atomicModifyIORef' ref $ \current ->
            if sharedRevision current /= sharedRevision shared
                then (current, True)
                else (foldr invalidateShared current ids, False)
        if retry then loop else return ()

resetShared :: SharedCache -> SharedCache
resetShared shared = SharedCache emptyCache revision revision Map.empty
  where
    revision = sharedRevision shared + 1

data ServerState = ServerState
  { _importCache :: IORef SharedCache
  -- ^ Shared import cache.  An IORef so background diagnostics and request
  --   handlers see the same graph after @textDocument/didChange@.
  , _errors :: IORef (Map J.Uri DocErrors)
  -- ^ Map from dhall files to their errors.  An IORef because didChange
  --   analysis runs in a background thread on a snapshot of the state; the
  --   fresh diagnostics must still reach the handlers.
  , _httpManager :: Maybe Dynamic
  -- ^ The http manager used by dhall's import infrastructure
  , _documents :: MVar Documents
  -- ^ Per-document analysis. Shared across handler snapshots.
  , _lspEnv :: IORef (Maybe (LanguageContextEnv ServerConfig))
  -- ^ Captured so background analysis can publish diagnostics.
  , _negativeImports :: IORef (Map Text (UTCTime, SomeException))
  -- ^ Remote imports that failed recently.  Retried after 30 seconds.
  , _importSources :: IORef (Map Chained ResolvedImportSource)
  -- ^ Source text fetched while typechecking imports, under the identity the
  --   loader gave each one.
  , _mirrorOrigins :: IORef (Map FilePath Chained)
  -- ^ Cache file or 'dhall-import:' name of a mirror, and the import it came from.
  }

-- | The errors of one open document, split by analysis stage.  Parse errors
--   describe the current text.  Import and type errors were computed from
--   'errSemanticText', the most recent text that parsed, so a later parse
--   error can keep the ones whose source slice is unchanged.
data DocErrors = DocErrors
  { errParse :: [DhallError]
  , errImports :: [J.Diagnostic]
  , errTypes :: [DhallError]
  , errSemanticText :: Text
  }

-- | A document after import resolution.
data PartialDocument = PartialDocument
  { partialTree :: Expr Src ImportHole
  -- ^ Each import that failed is a hole.
  , partialView :: Expr Src Void
  -- ^ Each hole filled with a stand-in of the right type, for showing types.
  --   The values of the stand-ins are made up.
  }

-- | The last analysis of one open document.
data DocSnap = DocSnap
  { snapVersion :: !(Maybe Int32)
  -- ^ Client version of 'snapText'.
  , snapGeneration :: !Int
  -- ^ Which analysis this is.  See 'Documents'.
  , snapText :: Text
  , snapLastGood :: Maybe Text
  -- ^ Text of the last analysis that parsed.  Navigation uses it when the
  --   buffer has a syntax error.
  , snapPrefix :: [(BindingKey, TypingContext Src)]
  -- ^ The typing context after each leading top-level @let@ that checked.  A
  --   later edit reuses the contexts of the bindings it did not change.
  , snapResolved :: Maybe PartialDocument
  , snapDependencies :: Set FilePath
  -- ^ Local files that resolving the imports read, or tried to read.
  , snapDependenciesUnknown :: Bool
  -- ^ 'True' while 'snapDependencies' cannot be relied on: the analysis of
  --   'snapText' has not finished, or loading its imports failed as a whole.
  }

-- | The open documents.  Analyses are numbered by one clock that is never
--   reset, so closing and reopening a file cannot give a new analysis the
--   number an old one still holds.
data Documents = Documents
  { openDocuments :: Map J.Uri DocSnap
  , analysisClock :: !Int
  }

newDocuments :: IO (MVar Documents)
newDocuments = newMVar (Documents Map.empty 0)

readDocuments :: MVar Documents -> IO (Map J.Uri DocSnap)
readDocuments = fmap openDocuments . readMVar

lookupDocument :: MVar Documents -> J.Uri -> IO (Maybe DocSnap)
lookupDocument documents uri_ = Map.lookup uri_ <$> readDocuments documents

-- | Start analysing @text@.  Every analysis of the document that started
--   earlier is now stale.
beginAnalysis
  :: MVar Documents -> J.Uri -> Maybe Int32 -> Text -> IO DocSnap
beginAnalysis documents uri_ version text =
  modifyMVar documents $ \Documents{..} -> do
    let previous = Map.lookup uri_ openDocuments
        generation = analysisClock + 1
        snap = DocSnap
          { snapVersion = version
          , snapGeneration = generation
          , snapText = text
          , snapLastGood = snapLastGood =<< previous
          , snapPrefix = maybe [] snapPrefix previous
          , snapResolved = Nothing
          , snapDependencies = foldMap snapDependencies previous
          , snapDependenciesUnknown = True
          }
    return (Documents (Map.insert uri_ snap openDocuments) generation, snap)

-- | Whether no later analysis has started and the document is still open.
isCurrent :: MVar Documents -> J.Uri -> DocSnap -> IO Bool
isCurrent documents uri_ started =
  maybe False ((== snapGeneration started) . snapGeneration)
    <$> lookupDocument documents uri_

-- | Finish the analysis that 'beginAnalysis' started.  @publish@ runs only if
--   it is still current, and returns the snapshot to store.  The documents stay
--   locked while it runs, so results cannot be published out of order or after
--   the document closed.
commitAnalysis
  :: MVar Documents -> J.Uri -> DocSnap -> (DocSnap -> IO DocSnap) -> IO ()
commitAnalysis documents uri_ started publish =
  modifyMVar_ documents $ \current@Documents{..} ->
    case Map.lookup uri_ openDocuments of
      Just snap
        | snapGeneration snap == snapGeneration started -> do
            snap' <- publish snap
            return current
              { openDocuments = Map.insert uri_ snap' openDocuments }
      _ ->
        return current

-- | Forget a document, running @publish@ before any other analysis can finish.
closeDocument :: MVar Documents -> J.Uri -> IO () -> IO ()
closeDocument documents uri_ publish =
  modifyMVar_ documents $ \current@Documents{..} -> do
    publish
    return current { openDocuments = Map.delete uri_ openDocuments }

-- | Drop what earlier analyses left for later ones to reuse, and revoke
--   those analyses so a worker that is still running cannot publish them.
forgetAnalyses :: MVar Documents -> IO ()
forgetAnalyses documents =
  modifyMVar_ documents $ \Documents{..} ->
    let bump snap =
            snap
                { snapGeneration = analysisClock + 1
                , snapPrefix = []
                , snapResolved = Nothing
                , snapDependenciesUnknown = True
                }
        revoked = Map.map bump openDocuments
        clock' = analysisClock + Map.size openDocuments
    in  return (Documents revoked clock')

-- | Revoke in-flight analyses of the given documents.
revokeAnalyses :: MVar Documents -> [J.Uri] -> IO ()
revokeAnalyses documents uris =
  modifyMVar_ documents $ \Documents{..} ->
    let bump uri_ (clock, docs) =
            case Map.lookup uri_ docs of
                Nothing ->
                    (clock, docs)
                Just snap ->
                    ( clock + 1
                    , Map.insert
                        uri_
                        snap
                            { snapGeneration = clock + 1
                            , snapResolved = Nothing
                            , snapDependenciesUnknown = True
                            }
                        docs
                    )
        (clock', docs') = foldr bump (analysisClock, openDocuments) uris
    in  return (Documents docs' clock')

makeLenses ''ServerState

readImportCache :: (MonadIO m, MonadState ServerState m) => m Cache
readImportCache = checkoutCache <$> checkoutImportCache

checkoutImportCache :: (MonadIO m, MonadState ServerState m) => m CacheCheckout
checkoutImportCache = do
    ref <- use importCache
    liftIO (checkoutShared <$> readIORef ref)

modifySharedCache
    :: (MonadIO m, MonadState ServerState m) => (SharedCache -> SharedCache) -> m ()
modifySharedCache f = do
    ref <- use importCache
    liftIO (atomicModifyIORef' ref (\shared -> (f shared, ())))

-- | Drop every cached identity of a local file from the shared cache.
invalidateImportPath
    :: (MonadIO m, MonadState ServerState m) => FilePath -> m ()
invalidateImportPath path = do
    ref <- use importCache
    liftIO (invalidatePathShared path ref)

commitImportCache
    :: (MonadIO m, MonadState ServerState m) => CacheCheckout -> Cache -> m ()
commitImportCache checkout cache' =
    modifySharedCache (commitShared checkout cache')

initialState :: IORef (Maybe (LanguageContextEnv ServerConfig)) -> IO ServerState
initialState _lspEnv = do
    _importCache <- newIORef emptySharedCache
    _errors <- newIORef Map.empty
    _documents <- newDocuments
    _negativeImports <- newIORef Map.empty
    _importSources <- newIORef Map.empty
    _mirrorOrigins <- newIORef Map.empty
    let _httpManager = Nothing
    return ServerState{..}
