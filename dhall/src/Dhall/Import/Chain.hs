{-# LANGUAGE NamedFieldPuns    #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards   #-}

{-# OPTIONS_GHC -Wall #-}

-- | Canonical import identities, local paths, and import chaining.
module Dhall.Import.Chain
    ( Canonicalize (..)
    , localToPath
    , localToPathWith
    , chainedFromLocalHere
    , chainedChangeMode
    , chainImport
    , chainImportQuietly
    , resolvedChild
    , rejectRemoteImport
    ) where

import Control.Monad              (when)
import Control.Monad.IO.Class     (MonadIO (..))
import Control.Monad.Trans.State.Strict (StateT)
import Dhall.Import.Errors
    ( Imported (..)
    , RemoteImportsDisabled (..)
    , throwMissingImport
    )
import Dhall.Import.Types
    ( Chained (..)
    , RemoteImportMode (..)
    , Status (..)
    )
import Dhall.Syntax
    ( Directory (..)
    , File (..)
    , FilePrefix (..)
    , Import (..)
    , ImportHashed (..)
    , ImportMode (..)
    , ImportType (..)
    , URL (..)
    )
import System.FilePath            ((</>))

import qualified Control.Monad.State.Strict       as State
import qualified Data.Text                        as Text
import qualified Dhall.Core                       as Core
import qualified Dhall.Map
import qualified System.Directory                 as Directory

class Semigroup path => Canonicalize path where
    canonicalize :: path -> path

-- |
-- >>> canonicalize (Directory {components = ["..",".."]})
-- Directory {components = ["..",".."]}
instance Canonicalize Directory where
    canonicalize (Directory []) = Directory []

    canonicalize (Directory ("." : components₀)) =
        canonicalize (Directory components₀)

    canonicalize (Directory (".." : components₀)) =
        case canonicalize (Directory components₀) of
            Directory [] ->
                Directory [ ".." ]
            Directory (".." : components₁) ->
                Directory (".." : ".." : components₁)
            Directory (_    : components₁) ->
                Directory components₁

    canonicalize (Directory (component : components₀)) =
        Directory (component : components₁)
      where
        Directory components₁ = canonicalize (Directory components₀)

instance Canonicalize File where
    canonicalize (File { directory, .. }) =
        File { directory = canonicalize directory, .. }

instance Canonicalize ImportType where
    canonicalize (Local prefix file) =
        Local prefix (canonicalize file)

    canonicalize (Remote (URL {..})) =
        Remote (URL { path = canonicalize path, headers = fmap (fmap canonicalize) headers, ..})

    canonicalize (Env name) =
        Env name

    canonicalize Missing =
        Missing

instance Canonicalize ImportHashed where
    canonicalize (ImportHashed hash importType) =
        ImportHashed hash (canonicalize importType)

instance Canonicalize Import where
    canonicalize (Import importHashed importMode) =
        Import (canonicalize importHashed) importMode

-- | Construct the file path corresponding to a local import. If the import is
--   _relative_ then the resulting path is also relative.
localToPath :: MonadIO io => FilePrefix -> File -> io FilePath
localToPath = localToPathWith Directory.getHomeDirectory

localToPathWith :: MonadIO io => IO FilePath -> FilePrefix -> File -> io FilePath
localToPathWith getHomeDirectory prefix file_ = liftIO $ do
    let File {..} = file_

    let Directory {..} = directory

    prefixPath <- case prefix of
        Home ->
            getHomeDirectory

        Absolute ->
            return "/"

        Parent ->
            return ".."

        Here ->
            return "."

    let cs = map Text.unpack (file : components)

    let cons component dir = dir </> component

    return (foldr cons prefixPath cs)

-- | Given a `Local` import construct the corresponding unhashed `Chained`
--   import (interpreting relative path as relative to the current directory).
chainedFromLocalHere :: FilePrefix -> File -> ImportMode -> Chained
chainedFromLocalHere prefix file mode = Chained $
     Import (ImportHashed Nothing (Local prefix (canonicalize file))) mode

-- | Adjust the import mode of a chained import
chainedChangeMode :: ImportMode -> Chained -> Chained
chainedChangeMode mode (Chained (Import importHashed _)) =
    Chained (Import importHashed mode)

-- | Chain imports, also typecheck and normalize headers if applicable.
--
--   A URL import that would fetch is rejected here, before headers are
--   normalized and before either cache is consulted.
--
--   Header normalization is stored on 'Status' so this module does not load
--   the header expression itself.
chainImport :: Chained -> Import -> StateT Status IO Chained
chainImport (Chained parent) child@(Import importHashed@(ImportHashed _ (Remote url)) _) = do
    let unresolved = Chained (canonicalize (parent <> child))
    rejectRemoteImport (canonicalize (parent <> child))
    Status { _normalizeHeadersIn } <- State.get
    url' <- _normalizeHeadersIn url
    let child' = child { importHashed = importHashed { importType = Remote url' } }
        resolved = Chained (canonicalize (parent <> child'))
    when (resolved /= unresolved) $
        State.modify'
            ( \s ->
                s
                    { _importChainAliases =
                        Dhall.Map.insert
                            unresolved
                            resolved
                            (_importChainAliases s)
                    }
            )
    return resolved

chainImport (Chained parent) child = do
    let chained = canonicalize (parent <> child)
    rejectRemoteImport chained
    return (Chained chained)

-- | Identity of a child import without evaluating headers or rejecting remotes.
--
--   Resolution already chained loaded imports and recorded header aliases.
--   Cache-key construction, type-checking, grafting, and cache lookups use
--   this so they do not repeat those effects.
chainImportQuietly :: Chained -> Import -> StateT Status IO Chained
chainImportQuietly parent child = do
    Status { _importChainAliases } <- State.get
    return (resolvedChild _importChainAliases parent child)

-- | The identity resolution gave @child@ inside @parent@, given the header
--   aliases it recorded in '_importChainAliases'.
resolvedChild
    :: Dhall.Map.Map Chained Chained -> Chained -> Import -> Chained
resolvedChild aliases parent child =
    case Dhall.Map.lookup unresolved aliases of
        Just resolved ->
            resolved
        Nothing ->
            unresolved
  where
    unresolved = Chained (canonicalize (chainedImport parent <> child))

-- | Fail a URL import that would fetch when 'RejectRemoteImports' is set.
--
--   @as Location@ does not fetch.  A relative import chained onto a remote
--   parent is remote, and is rejected unless its mode is 'Location'.
rejectRemoteImport :: Import -> StateT Status IO ()
rejectRemoteImport (Import (ImportHashed _ (Remote url)) mode)
    | mode /= Location = do
        Status { _remoteImportMode, _stack } <- State.get
        case _remoteImportMode of
            AllowRemoteImports ->
                return ()
            RejectRemoteImports ->
                throwMissingImport
                    (Imported
                        _stack
                        (RemoteImportsDisabled
                            (Text.unpack (Core.pretty (url { headers = Nothing })))
                        )
                    )
rejectRemoteImport _ =
    return ()
