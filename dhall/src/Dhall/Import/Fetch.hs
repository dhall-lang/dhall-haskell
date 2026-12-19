{-# LANGUAGE CPP                 #-}
{-# LANGUAGE NamedFieldPuns      #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE RecordWildCards     #-}

{-# OPTIONS_GHC -Wall #-}

-- | Fetch import source, remote contents, and origin-header expressions.
module Dhall.Import.Fetch
    ( recordFetched
    , fetchFresh
    , fetchBytes
    , fetchRemote
    , fetchRemoteBytes
    , emptyOriginHeaders
    , envOriginHeaders
    , defaultOriginHeaders
    , headersSrc
    ) where

import Control.Monad              (when)
import Control.Monad.Catch        (throwM)
import Control.Monad.IO.Class     (MonadIO (..))
import Control.Monad.Trans.State.Strict (StateT)
import Data.ByteString            (ByteString)
import Data.Text                  (Text)
import Data.Void                  (absurd)
import Dhall.Import.Chain         (localToPathWith)
import Dhall.Import.Errors
    ( Imported (..)
    , MissingEnvironmentVariable (..)
    , MissingFile (..)
    , MissingImports (..)
    , throwMissingImport
#ifndef WITH_HTTP
    , CannotImportHTTPURL (..)
#endif
    )
import Dhall.Import.Types
    ( ResolvedImportSource (..)
    , Status (..)
    , importSources
    , logWhen
    , remote
    , remoteBytes
    , zoom
    , _logImport
    )
import Dhall.Parser               (Src (..))
import Dhall.Util                 (LogPhase (..))
import Dhall.Syntax
    ( Expr (..)
    , Import (..)
    , ImportHashed (..)
    , ImportMode (..)
    , ImportType (..)
    , URL (..)
    )
import Text.Megaparsec
    ( SourcePos (SourcePos, sourceName, sourceLine, sourceColumn)
    , mkPos
    )

#ifdef WITH_HTTP
import Dhall.Import.HTTP
    ( fetchFromHttpUrl
    , fetchFromHttpUrlBytes
    , originHeadersFileExpr
    )
#endif
import Dhall.Import.Headers
    ( originHeadersTypeExpr
    , toHeaders
    )

import qualified Control.Monad.State.Strict       as State
import qualified Data.ByteString
import qualified Data.List.NonEmpty               as NonEmpty
import qualified Data.Text                        as Text
import qualified Data.Text.Encoding               as Encoding
import qualified Data.Text.IO
import qualified Dhall.Core                       as Core
import qualified Dhall.Map
import qualified System.Directory                 as Directory
import qualified System.Environment

recordFetched :: Text -> Text -> StateT Status IO ()
recordFetched location text = do
    Status { _stack, _keepImportSources } <- State.get
    let here = NonEmpty.head _stack
        source = ResolvedImportSource (Just text) location
    when _keepImportSources
        (zoom importSources (State.modify' (Dhall.Map.insert here source)))

-- | Fetch source code directly from disk/network
fetchFresh :: ImportType -> StateT Status IO Text
fetchFresh (Local prefix file) = do
    Status { _stack, _getHomeDirectory } <- State.get
    path <- liftIO $ localToPathWith _getHomeDirectory prefix file
    exists <- liftIO $ Directory.doesFileExist path
    if exists
        then do
            text <- liftIO $ Data.Text.IO.readFile path
            recordFetched (Text.pack path) text
            return text
        else throwMissingImport (Imported _stack (MissingFile path))

fetchFresh (Remote url) = do
    logWhen _logImport LogImport ("Fetching " <> Core.pretty (url { headers = Nothing }))
    Status { _remote } <- State.get
    text <- _remote url
    recordFetched (Core.pretty (url { headers = Nothing })) text
    return text

fetchFresh (Env env) = do
    Status { _stack } <- State.get
    x <- liftIO $ System.Environment.lookupEnv (Text.unpack env)
    case x of
        Just string -> do
            let text = Text.pack string
            recordFetched ("env:" <> env) text
            return text
        Nothing ->
                throwMissingImport (Imported _stack (MissingEnvironmentVariable env))

fetchFresh Missing = throwM (MissingImports [])

-- | Like `fetchFresh`, except for `Dhall.Syntax.Expr.Bytes`
fetchBytes :: ImportType -> StateT Status IO ByteString
fetchBytes (Local prefix file) = do
    Status { _stack, _getHomeDirectory } <- State.get
    path <- liftIO $ localToPathWith _getHomeDirectory prefix file
    exists <- liftIO $ Directory.doesFileExist path
    if exists
        then liftIO $ Data.ByteString.readFile path
        else throwMissingImport (Imported _stack (MissingFile path))

fetchBytes (Remote url) = do
    logWhen _logImport LogImport ("Fetching " <> Core.pretty (url { headers = Nothing }))
    Status { _remoteBytes } <- State.get
    _remoteBytes url

fetchBytes (Env env) = do
    Status { _stack } <- State.get
    x <- liftIO $ System.Environment.lookupEnv (Text.unpack env)
    case x of
        Just string ->
            return (Encoding.encodeUtf8 (Text.pack string))
        Nothing ->
            throwMissingImport (Imported _stack (MissingEnvironmentVariable env))
fetchBytes Missing = throwM (MissingImports [])

-- | Fetch the text contents of a URL
fetchRemote :: URL -> StateT Status IO Data.Text.Text
#ifndef WITH_HTTP
fetchRemote (url@URL { headers = maybeHeadersExpression }) = do
    let maybeHeaders = fmap toHeaders maybeHeadersExpression
    let urlString = Text.unpack (Core.pretty url)
    Status { _stack } <- State.get
    throwMissingImport (Imported _stack (CannotImportHTTPURL urlString maybeHeaders))
#else
fetchRemote url = do
    zoom remote (State.put fetchFromHTTP)
    fetchFromHTTP url
  where
    fetchFromHTTP :: URL -> StateT Status IO Data.Text.Text
    fetchFromHTTP (url'@URL { headers = maybeHeadersExpression }) = do
        let maybeHeaders = fmap toHeaders maybeHeadersExpression
        fetchFromHttpUrl url' maybeHeaders
#endif

-- | Fetch the text contents of a URL
fetchRemoteBytes :: URL -> StateT Status IO Data.ByteString.ByteString
#ifndef WITH_HTTP
fetchRemoteBytes (url@URL { headers = maybeHeadersExpression }) = do
    let maybeHeaders = fmap toHeaders maybeHeadersExpression
    let urlString = Text.unpack (Core.pretty url)
    Status { _stack } <- State.get
    throwMissingImport (Imported _stack (CannotImportHTTPURL urlString maybeHeaders))
#else
fetchRemoteBytes url = do
    zoom remoteBytes (State.put fetchFromHTTP)
    fetchFromHTTP url
  where
    fetchFromHTTP :: URL -> StateT Status IO Data.ByteString.ByteString
    fetchFromHTTP (url'@URL { headers = maybeHeadersExpression }) = do
        let maybeHeaders = fmap toHeaders maybeHeadersExpression
        fetchFromHttpUrlBytes url' maybeHeaders
#endif

-- | Empty origin headers used for remote contexts
--   (and fallback when nothing is set in env or config file)
emptyOriginHeaders :: Expr Src Import
emptyOriginHeaders = ListLit (Just (fmap absurd originHeadersTypeExpr)) mempty

-- | A fake Src to annotate headers expressions with.
--   We need to wrap headers expressions in a Note for nice error reporting,
--   and because ImportAlt handling only catches SourcedExceptions
headersSrc :: Src
headersSrc = Src {
        srcStart = SourcePos {
            sourceName = fakeSrcName,
            sourceLine = mkPos 1,
            sourceColumn = mkPos 1
        },
        srcEnd = SourcePos {
            sourceName = fakeSrcName,
            sourceLine = mkPos 1,
            sourceColumn = mkPos (Text.length fakeSrcText)
        },
        srcText = fakeSrcText
    }
  where
    fakeSrcText = "«Origin Header Configuration»"
    fakeSrcName = "[builtin]"

-- | Load headers only from the environment (used in tests)
envOriginHeaders :: Expr Src Import
envOriginHeaders = Note headersSrc (Embed (Import (ImportHashed Nothing (Env "DHALL_HEADERS")) Code))

-- | Load headers in env, falling back to config file
defaultOriginHeaders :: IO (Expr Src Import)
#ifndef WITH_HTTP
defaultOriginHeaders = return emptyOriginHeaders
#else
defaultOriginHeaders = do
    fromFile <- originHeadersFileExpr
    return (Note headersSrc (ImportAlt envOriginHeaders (Note headersSrc fromFile)))
#endif
