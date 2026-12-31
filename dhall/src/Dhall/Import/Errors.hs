{-# LANGUAGE DeriveAnyClass      #-}
{-# LANGUAGE DeriveDataTypeable  #-}
{-# LANGUAGE NamedFieldPuns      #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE RecordWildCards     #-}
{-# LANGUAGE TypeApplications    #-}

{-# OPTIONS_GHC -Wall #-}

-- | Import errors and their plain rendering.
module Dhall.Import.Errors
    ( Cycle (..)
    , ReferentiallyOpaque (..)
    , Imported (..)
    , MissingFile (..)
    , MissingEnvironmentVariable (..)
    , MissingImports (..)
    , throwMissingImport
    , isInputError
    , EnclosingImportFailed (..)
    , plainShowImportError
    , CannotImportHTTPURL (..)
    , RemoteImportsDisabled (..)
    , HashMismatch (..)
    , makeHashMismatchMessage
    , ImportResolutionDisabled (..)
    ) where

import Control.Exception
    ( Exception
    , IOException
    , SomeException
    , fromException
    , toException
    )
import Control.Monad.Catch        (MonadCatch, throwM)
import Data.List.NonEmpty         (NonEmpty)
import Data.Maybe                 (isJust)
import Data.Text                  (Text)
import Data.Text.Encoding.Error   (UnicodeException)
import Data.Typeable              (Typeable)
import Dhall.Import.Types         (Chained, HTTPHeader, PrettyHttpException)
import Dhall.Syntax               (Import)

import qualified Data.List.NonEmpty          as NonEmpty
import qualified Data.Text                   as Text
import qualified Dhall.Crypto
import qualified Dhall.Pretty.Internal

-- | An import failed because of a cycle in the import graph
newtype Cycle = Cycle
    { cyclicImport :: Import  -- ^ The offending cyclic import
    }
  deriving (Typeable)

instance Exception Cycle

instance Show Cycle where
    show (Cycle import_) =
        "\nCyclic import: " ++ Dhall.Pretty.Internal.prettyToString import_

{-| Dhall tries to ensure that all expressions hosted on network endpoints are
    weakly referentially transparent, meaning roughly that any two clients will
    compile the exact same result given the same URL.

    To be precise, a strong interpretaton of referential transparency means that
    if you compiled a URL you could replace the expression hosted at that URL
    with the compiled result.  Let's call this \"static linking\".  Dhall (very
    intentionally) does not satisfy this stronger interpretation of referential
    transparency since \"statically linking\" an expression (i.e. permanently
    resolving all imports) means that the expression will no longer update if
    its dependencies change.

    In general, either interpretation of referential transparency is not
    enforceable in a networked context since one can easily violate referential
    transparency with a custom DNS, but Dhall can still try to guard against
    common unintentional violations.  To do this, Dhall enforces that a
    non-local import may not reference a local import.

    Local imports are defined as:

    * A file

    * A URL with a host of @localhost@ or @127.0.0.1@

    All other imports are defined to be non-local
-}
newtype ReferentiallyOpaque = ReferentiallyOpaque
    { opaqueImport :: Import  -- ^ The offending opaque import
    } deriving (Typeable)

instance Exception ReferentiallyOpaque

instance Show ReferentiallyOpaque where
    show (ReferentiallyOpaque import_) =
        "\nLocal imports are not permitted from remote imports: " ++ Dhall.Pretty.Internal.prettyToString import_

-- | Extend another exception with the current import stack
data Imported e = Imported
    { importStack :: NonEmpty Chained  -- ^ Imports resolved so far, in reverse order
    , nested      :: e                 -- ^ The nested exception
    } deriving (Typeable)

instance Exception e => Exception (Imported e)

instance Show e => Show (Imported e) where
    show (Imported canonicalizedImports e) =
           concat (zipWith indent [0..] toDisplay)
        ++ "\n"
        ++ show e
      where
        indent n import_ =
            "\n" ++ replicate (2 * n) ' ' ++ "↳ " ++ Dhall.Pretty.Internal.prettyToString import_

        canonical = NonEmpty.toList canonicalizedImports

        -- Tthe final (outermost) import is fake to establish the base
        -- directory. Also, we need outermost-first.
        toDisplay = drop 1 (reverse canonical)

-- | Exception thrown when an imported file is missing
newtype MissingFile = MissingFile FilePath
    deriving (Typeable)

instance Exception MissingFile

instance Show MissingFile where
    show (MissingFile path) =
            "\n"
        <>  "\ESC[1;31mError\ESC[0m: Missing file "
        <>  path

-- | Exception thrown when an environment variable is missing
newtype MissingEnvironmentVariable = MissingEnvironmentVariable { name :: Text }
    deriving (Typeable)

instance Exception MissingEnvironmentVariable

instance Show MissingEnvironmentVariable where
    show MissingEnvironmentVariable{..} =
            "\n"
        <>  "\ESC[1;31mError\ESC[0m: Missing environment variable\n"
        <>  "\n"
        <>  "↳ " <> Text.unpack name

-- | List of Exceptions we encounter while resolving Import Alternatives
newtype MissingImports = MissingImports [SomeException]

instance Exception MissingImports

instance Show MissingImports where
    show (MissingImports []) =
            "\n"
        <>  "\ESC[1;31mError\ESC[0m: No valid imports"
    show (MissingImports [e]) = show e
    show (MissingImports es) =
            "\n"
        <>  "\ESC[1;31mError\ESC[0m: Failed to resolve imports. Error list:"
        <>  "\n"
        <>  concatMap (\e -> "\n" <> show e <> "\n") es

throwMissingImport :: (MonadCatch m, Exception e) => e -> m a
throwMissingImport e = throwM (MissingImports [toException e])

-- | A nested file contained import errors already recorded on 'Status'.
--
--   The enclosing import is not type-checked or cached.  The caller replaces
--   it with a placeholder and does not record a second message.
data EnclosingImportFailed = EnclosingImportFailed
    deriving (Show, Typeable)

instance Exception EnclosingImportFailed

-- | Whether an exception escaping an import means that the imported input
--   could not be read, fetched or decoded.
--
--   These are not wrapped in 'MissingImports', so @?@ does not recover from
--   them.  A caller collecting every import error can still report one against
--   the import that raised it.  Cancellation and internal failures are never
--   input errors.
isInputError :: SomeException -> Bool
isInputError e =
        isJust (fromException @IOException e)
    ||  isJust (fromException @UnicodeException e)
    ||  isJust (fromException @PrettyHttpException e)

-- | Render an import error without ANSI colour codes.
--
--   The 'Show' instances used by the CLI embed colour.  This is the same
--   text with those codes removed, for diagnostics and other plain output.
plainShowImportError :: SomeException -> String
plainShowImportError e = stripAnsi (show e)

stripAnsi :: String -> String
stripAnsi [] = []
stripAnsi ('\ESC' : rest) = stripAnsi (drop 1 (dropWhile (/= 'm') rest))
stripAnsi (c : rest) = c : stripAnsi rest

-- | Exception thrown when a HTTP url is imported but dhall was built without
-- the @with-http@ Cabal flag.
data CannotImportHTTPURL =
    CannotImportHTTPURL
        String
        (Maybe [HTTPHeader])
    deriving (Typeable)

instance Exception CannotImportHTTPURL

instance Show CannotImportHTTPURL where
    show (CannotImportHTTPURL url _mheaders) =
            "\n"
        <>  "\ESC[1;31mError\ESC[0m: Cannot import HTTP URL.\n"
        <>  "\n"
        <>  "Dhall was compiled without the 'with-http' flag.\n"
        <>  "\n"
        <>  "The requested URL was: "
        <>  url
        <>  "\n"

-- | Exception thrown when a URL import would fetch and remote imports are disabled.
data RemoteImportsDisabled = RemoteImportsDisabled String
    deriving (Typeable)

instance Exception RemoteImportsDisabled

instance Show RemoteImportsDisabled where
    show (RemoteImportsDisabled url) =
            "\n"
        <>  "\ESC[1;31mError\ESC[0m: Remote imports are disabled.\n"
        <>  "\n"
        <>  "The requested URL was: "
        <>  url
        <>  "\n"
        <>  "\n"
        <>  "This import was rejected by --no-remote.\n"
        <>  "Hashed URL imports are rejected too, including semantic-cache hits.\n"
        <>  "as Location, local files, and env imports are still allowed.\n"


-- | Exception thrown when an integrity check fails
data HashMismatch = HashMismatch
    { expectedHash :: Dhall.Crypto.SHA256Digest
    , actualHash   :: Dhall.Crypto.SHA256Digest
    } deriving (Typeable)

instance Exception HashMismatch

instance Show HashMismatch where
    show HashMismatch{..} =
            "\n"
        <>  "\ESC[1;31mError\ESC[0m: " <> makeHashMismatchMessage expectedHash actualHash

makeHashMismatchMessage :: Dhall.Crypto.SHA256Digest -> Dhall.Crypto.SHA256Digest -> String
makeHashMismatchMessage expectedHash actualHash =
    "Import integrity check failed\n"
        <>  "\n"
        <>  "Expected hash:\n"
        <>  "\n"
        <>  "↳ " <> show expectedHash <> "\n"
        <>  "\n"
        <>  "Actual hash:\n"
        <>  "\n"
        <>  "↳ " <> show actualHash <> "\n"

-- | A call to `assertNoImports` failed because there was at least one import
data ImportResolutionDisabled = ImportResolutionDisabled deriving (Exception)

instance Show ImportResolutionDisabled where
    show _ = "\nImport resolution is disabled"

