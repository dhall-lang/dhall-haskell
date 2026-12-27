{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE NamedFieldPuns      #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE RecordWildCards     #-}
{-# LANGUAGE ScopedTypeVariables #-}

{-# OPTIONS_GHC -Wall #-}

-- | Disk caches, merkle hashes, and expression hashing.
module Dhall.Import.Cache
    ( decodeSemanticCache
    , restoreMerkleHash
    , attachEdgeHash
    , fetchFromSemanticCache
    , writeExpressionToSemanticCache
    , writeToSemanticCache
    , SemisemanticPayload (..)
    , encodeExpression
    , hashExpression
    , hashExpressionToCode
    , computeMerkleSemisemanticHash
    , rawImportEdgeHash
    , loadedProductEdgeHash
    , unloadedImportEdgeHash
    , SemisemanticKey (..)
    , hashSemisemanticKey
    , fetchFromSemisemanticCache
    , writeToSemisemanticCache
    , decodeCachedType
    , semisemanticCacheDirectory
    ) where

import Control.Applicative        (Alternative (..))
import Control.Exception          (IOException)
import Control.Monad.Catch        (MonadCatch, catch)
import Control.Monad.IO.Class     (MonadIO (..))
import Control.Monad.State.Strict (MonadState, StateT)
import Data.Text                  (Text)
import Data.Void                  (Void, absurd)
import Dhall.Import.Chain         (chainImportQuietly)
import Dhall.Import.Types
    ( CacheWarning (..)
    , Chained (..)
    , ImportSemantics (..)
    , Status (..)
    , merkleHashCache
    , zoom
    )
import Dhall.Parser               (Src)
import Dhall.Syntax
    ( Chunks (..)
    , Expr (..)
    , Import (..)
    , ImportMode (..)
    )
import System.FilePath            ((</>))
import System.IO                  (stderr)

import qualified Codec.CBOR.Write                            as Write
import qualified Codec.Serialise
import qualified Control.Monad.State.Strict                  as State
import qualified Control.Monad.Trans.Maybe                   as Maybe
import qualified Data.ByteString
import qualified Data.ByteString.Lazy
import qualified Data.Sequence                               as Seq
import qualified Data.Text                                   as Text
import qualified Data.Text.Encoding                          as Encoding
import qualified Data.Text.IO
import qualified Dhall.Binary
import qualified Dhall.Context
import qualified Dhall.Core                                  as Core
import qualified Dhall.Crypto
import qualified Dhall.Map
import qualified Dhall.Substitution
import qualified Dhall.Syntax                                as Syntax
import qualified System.AtomicWrite.Writer.ByteString.Binary as AtomicWrite.Binary
import qualified System.Directory                            as Directory
import qualified System.Environment
import qualified System.FilePath                             as FilePath
import qualified System.Info

-- | Decode a semantic-cache entry by its integrity hash.
--
--   The result is the alpha-beta-normal form stored in the cache.  'Nothing'
--   means the entry is absent or cannot be decoded.  This does not fetch.
decodeSemanticCache
    :: Dhall.Crypto.SHA256Digest -> IO (Maybe (Expr Void Void))
decodeSemanticCache hash = do
    mbytes <-
        State.evalStateT
            (fetchFromSemanticCache (\_ -> pure ()) hash)
            CacheWarned
    return $ case mbytes of
        Nothing ->
            Nothing
        Just bytes ->
            case Dhall.Binary.decodeExpression
                    (Data.ByteString.Lazy.fromStrict bytes) of
                Left _ -> Nothing
                Right expr -> Just expr

-- | Copy a cached edge hash back into '_merkleHashCache' when that map has
--   no entry.  A later 'Status' that reuses '_cache' starts with an empty
--   merkle map.
restoreMerkleHash :: Chained -> ImportSemantics -> StateT Status IO ()
restoreMerkleHash import_ ImportSemantics { importEdgeHash } =
    case importEdgeHash of
        Nothing ->
            return ()
        Just hash -> do
            Status { _merkleHashCache } <- State.get
            case Dhall.Map.lookup import_ _merkleHashCache of
                Just _ ->
                    return ()
                Nothing ->
                    zoom merkleHashCache
                        (State.modify' (Dhall.Map.insert import_ hash))

-- | Record the edge hash computed while this import was loaded.
attachEdgeHash :: Chained -> ImportSemantics -> StateT Status IO ImportSemantics
attachEdgeHash import_ sem = do
    Status { _merkleHashCache } <- State.get
    return sem { importEdgeHash = Dhall.Map.lookup import_ _merkleHashCache }

-- Fetch encoded normal form from "semantic cache"
fetchFromSemanticCache
    :: (MonadState CacheWarning m, MonadCatch m, MonadIO m)
    => (Text -> IO ()) -> Dhall.Crypto.SHA256Digest
    -> m (Maybe Data.ByteString.ByteString)
fetchFromSemanticCache report expectedHash = Maybe.runMaybeT $ do
    cacheFile <- getCacheFile report "dhall" expectedHash
    Maybe.MaybeT (liftIO (readCacheFile cacheFile))

-- | Ensure that the given expression is present in the semantic cache. The
--   given expression should be alpha-beta-normal.
writeExpressionToSemanticCache :: Expr Void Void -> IO ()
writeExpressionToSemanticCache expression =
    -- Defaulting to not displaying the warning is for backwards compatibility
    -- with the old behavior
    State.evalStateT (writeToSemanticCache (\message -> Data.Text.IO.hPutStrLn stderr message) hash bytes) CacheWarned
  where
    bytes = encodeExpression expression

    hash = Dhall.Crypto.sha256Hash bytes

writeToSemanticCache
    :: (MonadState CacheWarning m, MonadCatch m, MonadIO m)
    => (Text -> IO ()) -> Dhall.Crypto.SHA256Digest
    -> Data.ByteString.ByteString
    -> m ()
writeToSemanticCache report hash bytes = do
    _ <- Maybe.runMaybeT $ do
        cacheFile <- getCacheFile report "dhall" hash
        Maybe.MaybeT (liftIO (writeCacheFile cacheFile bytes))
    return ()

data SemisemanticPayload
    = SemisemanticWellTyped
    -- ^ Tag 1.  The file type-checks, and the type is not in the entry.
    | SemisemanticCachedType Data.ByteString.ByteString
    -- ^ Tag 3.  CBOR of the denoted inferred type.  Tag 1 entries still decode.

semisemanticTypedTag :: Data.ByteString.ByteString
semisemanticTypedTag = Data.ByteString.singleton 1

semisemanticTypeTag :: Data.ByteString.ByteString
semisemanticTypeTag = Data.ByteString.singleton 3

encodeSemisemanticPayload :: SemisemanticPayload -> Data.ByteString.ByteString
encodeSemisemanticPayload SemisemanticWellTyped =
    semisemanticTypedTag
encodeSemisemanticPayload (SemisemanticCachedType bytes) =
    semisemanticTypeTag <> bytes

decodeSemisemanticPayload
    :: Data.ByteString.ByteString -> Maybe SemisemanticPayload
decodeSemisemanticPayload bytes =
    case Data.ByteString.uncons bytes of
        Just (1, rest)
            | Data.ByteString.null rest ->
                Just SemisemanticWellTyped
        Just (3, rest)
            | not (Data.ByteString.null rest) ->
                Just (SemisemanticCachedType rest)
        _ ->
            Nothing

-- | Directory under @$XDG_CACHE_HOME@ (usually @~/.cache@) for Code imports
-- without integrity checks.
--
-- The older semisemantic cache used @dhall-haskell/@ and stored a full normal
-- form keyed by a hash of the fully resolved expression. @dhall-haskell-v2/@
-- used a key that dropped import modes, unused @?@ arms, ordered context, and
-- substitution order. This folder uses a different key, so the files must not
-- be mixed. The @-v3@ suffix is only a directory name to keep the layouts apart.
semisemanticCacheDirectory :: FilePath
semisemanticCacheDirectory = "dhall-haskell-v3"

-- | Mode tag mixed into a raw import's edge hash.
--
-- @as Text@ and @as Bytes@ of the same bytes must not share an edge: a parent
-- that embeds the result would otherwise keep a stale type after a mode-only
-- edit.  Code edges use the child's merkle or integrity hash.
rawImportEdgeHash :: ImportMode -> Dhall.Crypto.SHA256Digest -> Dhall.Crypto.SHA256Digest
rawImportEdgeHash mode contentHash =
    Dhall.Crypto.sha256Hash (modePrefix <> Dhall.Crypto.unSHA256Digest contentHash)
  where
    modePrefix = case mode of
        RawText  -> "asText:"
        RawBytes -> "asBytes:"
        Location -> "asLocation:"
        Code     ->
            -- Exhaustive match only. Code edges use the merkle or integrity hash.
            "asCode:"

-- | Hash of the product that actually loaded.
--
-- Used when a syntax-based merkle key cannot be built, or when a reused
-- cache lost the stored edge. The hash follows the loaded tree, so a
-- parent key still changes when that product changes. This is not an
-- integrity hash: the tree may be type-checked and still unnormalized.
loadedProductEdgeHash :: Expr Void Void -> Dhall.Crypto.SHA256Digest
loadedProductEdgeHash = hashExpression

-- | Path-stable sentinel for an import that was not loaded.
--
-- A declared integrity hash is not a substitute: an editor load with
-- verification off names the source product, which can differ from that
-- digest after the frozen file changes. A loaded child uses
-- 'loadedProductEdgeHash' instead, so the parent key still follows that
-- product.
unloadedImportEdgeHash :: Chained -> Dhall.Crypto.SHA256Digest
unloadedImportEdgeHash child =
    Dhall.Crypto.sha256Hash
        (Encoding.encodeUtf8 (Core.pretty (chainedImport child)))

-- | Edge hash of a child import for building a parent's merkle key.
--
-- Prefer the hash of the product that was actually loaded. A source load
-- stores that hash in '_merkleHashCache'. A frozen import whose integrity
-- check was skipped stores the source-derived merkle hash. A verified
-- frozen load, including a semantic-cache hit, stores the declared
-- integrity hash. If that stored hash is missing and the child is still
-- in '_cache', the child's loaded tree is hashed. A child that was not
-- loaded contributes a path-stable sentinel rather than the declared
-- digest.
edgeHashOf :: Chained -> StateT Status IO Dhall.Crypto.SHA256Digest
edgeHashOf child = do
    Status { _merkleHashCache, _cache } <- State.get

    case Dhall.Map.lookup child _merkleHashCache of
        Just merkleHash ->
            return merkleHash
        Nothing ->
            case Dhall.Map.lookup child _cache of
                Just ImportSemantics { importSemantics } ->
                    return (loadedProductEdgeHash importSemantics)
                Nothing ->
                    return (unloadedImportEdgeHash child)

replaceEmbedsWithEdgeHashes
    :: Chained
    -> Expr Void Import
    -> StateT Status IO (Expr Void Void)
replaceEmbedsWithEdgeHashes parent =
    Syntax.subExpressionsWith
        (\childImport -> do
            child <- chainImportQuietly parent childImport
            edgeHash <- edgeHashOf child
            return (BytesLit (Dhall.Crypto.unSHA256Digest edgeHash))
        )
        (replaceEmbedsWithEdgeHashes parent)

-- | Ordered binding encoded for a cache-key fingerprint.
--
-- A Dhall record would drop repeated context names and would sort keys, so
-- the fingerprint is a list of @{ name, value }@ records in the order the
-- type-checker and substitution walker observe.
orderedBindingList :: [(Text, Expr Void Void)] -> Expr Void Void
orderedBindingList pairs =
    ListLit Nothing (Seq.fromList (map bindingRecord pairs))
  where
    bindingRecord (name, value) =
        RecordLit
            ( Dhall.Map.fromList
                [ ("name", Core.makeRecordField (TextLit (Chunks [] name)))
                , ("value", Core.makeRecordField value)
                ]
            )

fingerprintStartingContext
    :: Dhall.Context.Context (Expr Src Void) -> Dhall.Crypto.SHA256Digest
fingerprintStartingContext context =
    hashExpression
        ( orderedBindingList
            [ (name, Core.denote value)
            | (name, value) <- Dhall.Context.toList context
            ]
        )

fingerprintSubstitutions
    :: Dhall.Substitution.Substitutions Src Void -> Dhall.Crypto.SHA256Digest
fingerprintSubstitutions substitutionMap =
    hashExpression
        ( orderedBindingList
            [ (name, Core.denote value)
            | (name, value) <- Dhall.Map.toList substitutionMap
            ]
        )

-- | Structured input to a semisemantic cache key.
--
-- Built from the syntax resolution actually kept, the loaded child edges,
-- and the current typing environment. Unused @?@ arms are not part of this
-- value.
data SemisemanticKey = SemisemanticKey
    { semisemanticSkeleton :: Expr Void Void
    -- ^ Denoted selected syntax with each remaining import replaced by its
    --   edge hash.
    , semisemanticContextHash :: Dhall.Crypto.SHA256Digest
    -- ^ Fingerprint of the ordered starting context.
    , semisemanticSubstitutionsHash :: Dhall.Crypto.SHA256Digest
    -- ^ Fingerprint of substitutions in insertion order.
    }

-- | Hash a structured semisemantic key.
hashSemisemanticKey :: SemisemanticKey -> Dhall.Crypto.SHA256Digest
hashSemisemanticKey SemisemanticKey {..} =
    Dhall.Crypto.sha256Hash
        ( Dhall.Crypto.unSHA256Digest (hashExpression semisemanticSkeleton)
       <> Dhall.Crypto.unSHA256Digest semisemanticContextHash
       <> Dhall.Crypto.unSHA256Digest semisemanticSubstitutionsHash
        )

-- | Hash used as the on-disk cache key for a Code import with no integrity
-- check.
--
-- @chosenImport@ must already be the syntax resolution kept: unused @?@
-- arms removed. Each remaining import is replaced by the edge of the
-- product that loaded. Child identities come from resolution aliases, so
-- key construction does not chain imports or evaluate headers.
computeMerkleSemisemanticHash
    :: Chained
    -> Expr Src Import
    -> StateT Status IO Dhall.Crypto.SHA256Digest
computeMerkleSemisemanticHash parent chosenImport = do
    let denotedChosen = Core.denote chosenImport

    skeleton <- replaceEmbedsWithEdgeHashes parent denotedChosen

    (contextHash, substitutionsHash) <- memoizedMerkleFingerprints

    return
        ( hashSemisemanticKey
            SemisemanticKey
                { semisemanticSkeleton = skeleton
                , semisemanticContextHash = contextHash
                , semisemanticSubstitutionsHash = substitutionsHash
                }
        )

memoizedMerkleFingerprints
    :: StateT Status IO (Dhall.Crypto.SHA256Digest, Dhall.Crypto.SHA256Digest)
memoizedMerkleFingerprints = do
    Status {..} <- State.get

    contextHash <- case _merkleContextFingerprint of
        Just cached ->
            return cached
        Nothing -> do
            let hashed = fingerprintStartingContext _startingContext
            State.modify' (\s -> s { _merkleContextFingerprint = Just hashed })
            return hashed

    substitutionsHash <- case _merkleSubstitutionsFingerprint of
        Just cached ->
            return cached
        Nothing -> do
            let hashed = fingerprintSubstitutions _substitutions
            State.modify' (\s -> s { _merkleSubstitutionsFingerprint = Just hashed })
            return hashed

    return (contextHash, substitutionsHash)

fetchFromSemisemanticCache
    :: (MonadState CacheWarning m, MonadCatch m, MonadIO m)
    => (Text -> IO ()) -> Dhall.Crypto.SHA256Digest
    -> m (Maybe SemisemanticPayload)
fetchFromSemisemanticCache report semisemanticHash = Maybe.runMaybeT $ do
    cacheFile <- getCacheFile report semisemanticCacheDirectory semisemanticHash
    bytes <- Maybe.MaybeT (liftIO (readCacheFile cacheFile))
    Maybe.MaybeT (return (decodeSemisemanticPayload bytes))

writeToSemisemanticCache
    :: (MonadState CacheWarning m, MonadCatch m, MonadIO m)
    => (Text -> IO ()) -> Dhall.Crypto.SHA256Digest
    -> SemisemanticPayload
    -> m ()
writeToSemisemanticCache report semisemanticHash payload = do
    _ <- Maybe.runMaybeT $ do
        cacheFile <- getCacheFile report semisemanticCacheDirectory semisemanticHash
        Maybe.MaybeT
            ( liftIO
                ( writeCacheFile
                    cacheFile
                    (encodeSemisemanticPayload payload)
                )
            )
    return ()

-- | Read a cache file. A missing file, a concurrent delete, or any other
--   expected I/O failure is a miss.
readCacheFile :: FilePath -> IO (Maybe Data.ByteString.ByteString)
readCacheFile cacheFile =
    catch
        (Just <$> Data.ByteString.readFile cacheFile)
        (\(_ :: IOException) -> return Nothing)

-- | Write a cache file. An unwritable directory or any other expected I/O
--   failure skips the write. 'Just' '()' means the write succeeded.
writeCacheFile :: FilePath -> Data.ByteString.ByteString -> IO (Maybe ())
writeCacheFile cacheFile bytes =
    catch
        (AtomicWrite.Binary.atomicWriteFile cacheFile bytes >> return (Just ()))
        (\(_ :: IOException) -> return Nothing)

getCacheFile
    :: (MonadCatch m, Alternative m, MonadState CacheWarning m, MonadIO m)
    => (Text -> IO ()) -> FilePath -> Dhall.Crypto.SHA256Digest -> m FilePath
getCacheFile report cacheName hash = do
    cacheDirectory <- getOrCreateCacheDirectory report cacheName

    let cacheFile = cacheDirectory </> ("1220" <> show hash)

    return cacheFile

getOrCreateCacheDirectory
    :: (MonadCatch m, Alternative m, MonadState CacheWarning m, MonadIO m)
    => (Text -> IO ()) -> FilePath -> m FilePath
getOrCreateCacheDirectory report cacheName = do
    let warn message = do
            cacheWarningStatus <- State.get

            case cacheWarningStatus of
                CacheNotWarned -> liftIO (report (Text.pack message))
                CacheWarned    -> return ()

            State.put CacheWarned

            empty

    let handler action dir (ioex :: IOException) = do
            let ioExMsg =
                     "When trying to " <> action <> ":\n"
                  <> "\n"
                  <> "↳ " <> dir <> "\n"
                  <> "\n"
                  <> "... the following exception was thrown:\n"
                  <> "\n"
                  <> "↳ " <> show ioex <> "\n"

            warn ioExMsg

    let setPermissions dir = do
            let private = transform Directory.emptyPermissions
                    where
                        transform =
                            Directory.setOwnerReadable   True
                          . Directory.setOwnerWritable   True
                          . Directory.setOwnerSearchable True

            catch
                (liftIO (Directory.setPermissions dir private))
                (handler "correct the permissions for" dir)

    let assertPermissions dir = do
            let accessible path =
                    Directory.readable   path
                 && Directory.writable   path
                 && Directory.searchable path

            permissions <-
                catch (liftIO (Directory.getPermissions dir))
                      (handler "get permissions of" dir)

            if accessible permissions
                then
                    return ()
                else do
                    let render f = if f permissions then "✓" else "✗"
                    let message =
                             "The directory:\n"
                          <> "\n"
                          <> "↳ " <> dir <> "\n"
                          <> "\n"
                          <> "... does not give you permission to read, write, or search files.\n\n"
                          <> "\n"
                          <> "The directory's current permissions are:\n"
                          <> "\n"
                          <> "• " <> render Directory.readable <> " readable\n"
                          <> "• " <> render Directory.writable <> " writable\n"
                          <> "• " <> render Directory.searchable <> " searchable\n"

                    warn message

    let existsDirectory dir =
            catch (liftIO (Directory.doesDirectoryExist dir))
                  (handler "check the existence of" dir)

    let existsFile path =
            catch (liftIO (Directory.doesFileExist path))
                  (handler "check the existence of" path)

    let createDirectory dir =
            catch (liftIO (Directory.createDirectory dir))
                  (handler "create" dir)

    let assertDirectory dir = do
            existsDir <- existsDirectory dir

            if existsDir
                then
                    assertPermissions dir

                else do
                    existsFile' <- existsFile dir

                    if existsFile'
                        then do
                            let message =
                                     "The given path:\n"
                                  <> "\n"
                                  <> "↳ " <> dir <> "\n"
                                  <> "\n"
                                  <> "... already exists but is not a directory.\n"

                            warn message

                        else do
                            assertDirectory (FilePath.takeDirectory dir)

                            createDirectory dir

                            setPermissions dir

    cacheBaseDirectory <- getCacheBaseDirectory report

    let directory = cacheBaseDirectory </> cacheName

    let message =
             "Could not get or create the default cache directory:\n"
          <> "\n"
          <> "↳ " <> directory <> "\n"
          <> "\n"
          <> "You can enable caching by creating it if needed and setting read,\n"
          <> "write and search permissions on it or providing another cache base\n"
          <> "directory by setting the $XDG_CACHE_HOME environment variable.\n"
          <> "\n"

    assertDirectory directory <|> warn message

    return directory

getCacheBaseDirectory
    :: (MonadState CacheWarning m, Alternative m, MonadIO m) => (Text -> IO ()) -> m FilePath
getCacheBaseDirectory report = alternative₀ <|> alternative₁ <|> alternative₂
  where
    alternative₀ = do
        maybeXDGCacheHome <-
          liftIO (System.Environment.lookupEnv "XDG_CACHE_HOME")

        case maybeXDGCacheHome of
            Just xdgCacheHome -> return xdgCacheHome
            Nothing           -> empty

    alternative₁
        | isWindows = do
            maybeLocalAppDirectory <-
              liftIO (System.Environment.lookupEnv "LOCALAPPDATA")

            case maybeLocalAppDirectory of
                Just localAppDirectory -> return localAppDirectory
                Nothing                -> empty

        | otherwise = do
            maybeHomeDirectory <-
              liftIO (System.Environment.lookupEnv "HOME")

            case maybeHomeDirectory of
                Just homeDirectory -> return (homeDirectory </> ".cache")
                Nothing            -> empty

        where isWindows = System.Info.os == "mingw32"

    alternative₂ = do
        cacheWarningStatus <- State.get

        let message =
                "Could not locate a cache base directory from the environment.\n"
             <> "\n"
             <> "You can provide a cache base directory by pointing the $XDG_CACHE_HOME\n"
             <> "environment variable to a directory with read and write permissions.\n"

        case cacheWarningStatus of
            CacheNotWarned ->
                liftIO (report message)
            CacheWarned ->
                return ()

        State.put CacheWarned

        empty

encodeExpression :: Expr Void Void -> Data.ByteString.ByteString
encodeExpression expression = bytesStrict
  where
    intermediateExpression :: Expr Void Import
    intermediateExpression = fmap absurd expression

    encoding = Codec.Serialise.encode intermediateExpression

    bytesStrict = Write.toStrictByteString encoding

-- | Hash a fully resolved, αβ-normal expression
--
-- The argument must already be β-normalized and α-normalized.  The semantic
-- integrity check is defined as the SHA-256 of the binary encoding of that
-- αβ-normal form.  Hashing a typechecked-but-unreduced tree (for example the
-- result of 'load' of an unhashed @Code@ import) produces a value that is
-- __not__ a valid integrity hash.
hashExpression :: Expr Void Void -> Dhall.Crypto.SHA256Digest
hashExpression = Dhall.Crypto.sha256Hash . encodeExpression

{-| Convenience utility to hash a fully resolved, αβ-normal expression and
    return the base-16 encoded hash with the @sha256:@ prefix

    In other words, the output of this function can be pasted into Dhall
    source code to add an integrity check to an import.

    As with 'hashExpression', the argument must already be αβ-normal.
-}
hashExpressionToCode :: Expr Void Void -> Text
hashExpressionToCode expr =
    "sha256:" <> Text.pack (show (hashExpression expr))

-- | Decode a type stored in the semisemantic cache.
decodeCachedType :: Data.ByteString.ByteString -> Maybe (Expr Src Void)
decodeCachedType bytesStrict =
    case Dhall.Binary.decodeExpression (Data.ByteString.Lazy.fromStrict bytesStrict) of
        Left _ ->
            Nothing
        Right expr ->
            Just (Core.renote expr)

