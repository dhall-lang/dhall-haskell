-- | This module contains the implementation of the @dhall repl@ subcommand

{-# LANGUAGE CPP               #-}
{-# LANGUAGE FlexibleContexts  #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NamedFieldPuns    #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards   #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE ViewPatterns      #-}

module Dhall.Repl
    ( -- * Repl
      repl
    , replWithLogFlags
    , ReplLimits (..)
    , noReplLimits
    ) where

import Control.Exception
    ( Exception
    , SomeException
    , displayException
    , evaluate
    , fromException
    , throwIO
    )
import Control.Monad     (forM, forM_, when)
#if !(MIN_VERSION_base(4,13,0))
import Control.Monad.Fail (MonadFail)
#endif
import Control.Monad.IO.Class              (MonadIO, liftIO)
import Control.Monad.State.Class           (MonadState, get, modify, put)
import Control.Monad.State.Strict          (evalStateT)
import Data.Char                           (isSpace)
import Data.Int                            (Int64)
import Data.List
    ( dropWhileEnd
    , groupBy
    , isPrefixOf
    , nub
    )
import Data.Maybe                          (mapMaybe)
import Data.Text                           (Text)
import Data.Void                           (Void)
import Dhall.Bounded
    ( Bound (..)
    , WorkLimit (..)
    , cutoffDisplay
    , prettyBounded
    , runLimited
    )
import Dhall.Eval                          (Quoted (..))
import Dhall.Import                        (hashExpressionToCode)
import Dhall.Parser                        (Parser (..))
import Dhall.Pretty                        (Ann, CharacterSet (..))
import Prettyprinter                       (Doc)
import Dhall.Src                           (Src)
import System.Console.Haskeline            (Interrupt (..))
import System.Console.Haskeline.Completion (Completion, simpleCompletion)
import System.Directory                    (getDirectoryContents)
import System.Environment                  (getEnvironment)

import qualified Control.Monad.Fail                  as Fail
import qualified Control.Monad.Trans.State.Strict    as State
import qualified Data.HashSet
import qualified Data.Text                           as Text
import qualified Data.Text.IO                        as Text.IO
import qualified Data.Text.Lazy                      as Lazy.Text
import qualified Dhall
import qualified Dhall.Context
import qualified Dhall.Core
import qualified Dhall.Core                          as Dhall
    ( Expr
    , Import
    , Var (V)
    )
import qualified Dhall.Core                          as Expr (Expr (..))
import qualified Dhall.Import                        as Dhall
import qualified Dhall.Map                           as Map
import qualified Dhall.Parser                        as Dhall
import qualified Dhall.Parser.Expression             as Parser.Expression
import qualified Dhall.Pretty
import qualified Dhall.Pretty.Internal
import qualified Dhall.Repl.Line                     as Repline
import qualified Dhall.Syntax                        as Syntax
import qualified Dhall.TypeCheck                     as Dhall
import qualified Dhall.Util                          as Util
import qualified Dhall.Version                       as Meta
import qualified Prettyprinter                       as Pretty
import qualified Prettyprinter.Render.Terminal       as Pretty (renderIO)
import qualified System.AtomicWrite.Writer.LazyText  as AtomicWrite.LazyText
import qualified System.Console.ANSI
import qualified System.Console.Haskeline.Completion as Haskeline
import qualified System.IO
import qualified Text.Megaparsec                     as Megaparsec

#if MIN_VERSION_haskeline(0,8,0)
import qualified Control.Monad.Catch
#else
import qualified System.Console.Haskeline.MonadException
#endif

type Repl = Repline.HaskelineT (State.StateT Env IO)

-- | Attach a detailed type-error explanation when @--explain@ is set.
whenExplaining :: Bool -> IO a -> IO a
whenExplaining True = Dhall.detailed
whenExplaining False = id

-- | Resource limits from @dhall repl@ command-line flags.
data ReplLimits = ReplLimits
    { replMaxOutputSize     :: Maybe Int
    , replMaxAllocation     :: Maybe Int64
    , replMaxEvaluationTime :: Maybe Int
    , replCSE               :: Maybe Dhall.Core.CSEOptions
    }

-- | No limits (the default when flags are omitted).
noReplLimits :: ReplLimits
noReplLimits =
    ReplLimits
        { replMaxOutputSize = Nothing
        , replMaxAllocation = Nothing
        , replMaxEvaluationTime = Nothing
        , replCSE = Nothing
        }

-- | Implementation of the @dhall repl@ subcommand
repl :: CharacterSet -> Bool -> ReplLimits -> Dhall.RemoteImportMode -> IO ()
repl characterSet explain limits remoteImportMode =
    replWithLogFlags
        characterSet
        explain
        limits
        remoteImportMode
        Dhall.defaultLogFlags
        Dhall.HappyParser

-- | Implementation of the @dhall repl@ subcommand with progress logging flags
replWithLogFlags
    :: CharacterSet
    -> Bool
    -> ReplLimits
    -> Dhall.RemoteImportMode
    -> Dhall.LogFlags
    -> Dhall.ParserImplementation
    -> IO ()
replWithLogFlags characterSet explain limits remoteImportMode logFlags parserImplementation =
    whenExplaining explain io
  where
    io =
      evalStateT
        ( Repline.evalRepl
            banner
            ( dontCrash . eval )
            options
            ( Just optionsPrefix )
            ( Just "paste" )
            completer
            greeter
            finaliser
        )
        (emptyEnv
            { characterSet
            , explain
            , replLimits = limits
            , envRemoteImportMode = remoteImportMode
            , envLogFlags = logFlags
            , envParserImplementation = parserImplementation
            })

    banner = pure . \case
      Repline.SingleLine -> turnstile <> " "
      Repline.MultiLine  -> "| "

    turnstile =
      case characterSet of
        Unicode -> "⊢"
        ASCII   -> "|-"

data Env = Env
  { envBindings          :: Dhall.Context.Context Binding
  , envContext           :: Dhall.TypingContext Src
  , envIt                :: Maybe Dhall.CheckedBinding
  , explain              :: Bool
  , characterSet         :: CharacterSet
  , outputHandle         :: Maybe System.IO.Handle
  , replLimits           :: ReplLimits
  , envRemoteImportMode  :: Dhall.RemoteImportMode
  , envLogFlags          :: Dhall.LogFlags
  , envParserImplementation :: Dhall.ParserImplementation
  , replaying            :: Bool
  }


-- | Named @:let@ bindings, plus the latest implicit @it@ if there is one.
--
--   Implicit @it@ is kept in its own slot and inserted in front of named
--   bindings, so it shadows an explicit @:let it@ and does not accumulate
--   as a stack of earlier results across successful expressions.
--
--   The stored value is the evaluated result. Inserting it does not
--   evaluate the printed normal form again.
contextWithIt :: Env -> Dhall.TypingContext Src
contextWithIt Env { envContext, envIt } =
  case envIt of
    Nothing ->
      envContext

    Just checked ->
      Dhall.extendCheckedBinding "it" checked envContext


emptyEnv :: Env
emptyEnv =
  Env
    { envBindings = Dhall.Context.empty
    , envContext = Dhall.emptyTypingContext
    , envIt = Nothing
    , explain = False
    , characterSet = Unicode
    , outputHandle = Just System.IO.stdout
    , replLimits = noReplLimits
    , envRemoteImportMode = Dhall.AllowRemoteImports
    , envLogFlags = Dhall.defaultLogFlags
    , envParserImplementation = Dhall.HappyParser
    , replaying = False
    }


data Binding = Binding
  { bindingExpr :: Dhall.Expr Dhall.Src Void
  , bindingType :: Dhall.Expr Dhall.Src Void
  }


parseAndLoad
  :: (MonadIO m, MonadState Env m) => String -> m ( Dhall.Expr Dhall.Src Void)
parseAndLoad src = do
  Env { envParserImplementation } <- get
  parsed <-
    case Dhall.exprFromTextWith envParserImplementation "(input)" (Text.pack src <> "\n") of
      Left e ->
        liftIO ( throwIO e )

      Right a ->
        return a

  loadHere parsed

-- | Resolve imports using the REPL's remote-import mode.
loadHere
    :: (MonadIO m, MonadState Env m)
    => Dhall.Expr Dhall.Src Dhall.Import
    -> m (Dhall.Expr Dhall.Src Void)
loadHere expression = do
    Env { envRemoteImportMode, envLogFlags, envParserImplementation } <- get
    let status =
            (Dhall.emptyStatus ".")
                { Dhall._remoteImportMode = envRemoteImportMode
                , Dhall._logFlags = envLogFlags
                , Dhall._parserImplementation = envParserImplementation
                }
    -- Evaluation stays on the inlined tree, so this load does not build a
    -- shared twin.  Type-checking happens later in 'typeCheck', under the
    -- allocation limit, including for closed input.
    liftIO (State.evalStateT (Dhall.loadWith expression) status)


-- | A work limit stopped a REPL command.  The message matches the CLI.
data ReplWorkLimit = ReplWorkLimit WorkLimit
  deriving (Show)

instance Exception ReplWorkLimit

workLimitMessage :: WorkLimit -> Text
workLimitMessage AllocationExceeded =
  "Error: evaluation exceeded --max-allocation"
workLimitMessage TimeExceeded =
  "Error: evaluation exceeded --max-evaluation-time"

-- | Apply allocation and time limits once around one evaluation command.
--
--   The command runs as a 'State.StateT' action so the allocation counter
--   lives on one thread.  Nested commands must not re-arm that counter:
--   doing so would reset or disable the outer limit.  A limit failure is
--   thrown so @:load@ can restore the previous context.
applyWorkLimits
  :: (MonadIO m, MonadState Env m)
  => (Env -> IO (a, Env))
  -> m a
applyWorkLimits run = do
  env <- get

  let allocation = replMaxAllocation (replLimits env)
      timeout = fmap secondsToMicros (replMaxEvaluationTime (replLimits env))

  outcome <-
    liftIO $
      case (allocation, timeout) of
        (Nothing, Nothing) ->
          Right <$> run env
        _ ->
          runLimited allocation timeout (run env)

  case outcome of
    Left reason ->
      liftIO (throwIO (ReplWorkLimit reason))

    Right (value, newEnv) -> do
      put newEnv
      return value

eval :: ( MonadIO m, MonadState Env m ) => String -> m ()
eval src = do
  prepared <-
    applyWorkLimits (\env -> State.runStateT (evalPrepare src) env)
  publishOutput True prepared

evalPrepare :: ( MonadIO m, MonadState Env m ) => String -> m PreparedOutput
evalPrepare src = do
  loaded <-
    parseAndLoad src

  exprType <-
    typeCheck loaded

  env <- get

  when (Dhall._logNF (envLogFlags env)) $
      Util.printLog Util.LogNF "Normalizing REPL input"

  -- Evaluate once and keep that value as `it`. The quote below is only for
  -- display: a truncated or CSE-rewritten print must not replace the value
  -- that later commands see.
  let context = contextWithIt env

      checked = Dhall.evaluateAlreadyChecked context exprType loaded

      limits = replLimits env

      normalized =
        case (replMaxOutputSize limits, replCSE limits) of
          (Just nbytes, Nothing) ->
            Dhall.quoteCheckedValueBounded nbytes context checked

          _ ->
            QuotedComplete (Dhall.quoteCheckedValue context checked)

  modify ( \e -> e { envIt = Just checked } )

  prepareQuoted normalized



typeOf :: ( MonadFail m, MonadIO m, MonadState Env m ) => String -> m ()
typeOf src = do
  (spaced, prepared) <-
    applyWorkLimits (\env -> State.runStateT (typeOfPrepare src) env)
  publishOutput spaced prepared

typeOfPrepare
  :: ( MonadFail m, MonadIO m, MonadState Env m )
  => String -> m (Bool, PreparedOutput)
typeOfPrepare src = do
  loaded <-
    parseAndLoad src

  env <- get

  case (replMaxOutputSize (replLimits env), replCSE (replLimits env)) of
    (Just nbytes, Nothing) -> do
      let wrap = whenExplaining (explain env)

      when (Dhall._logTypecheck (envLogFlags env)) $
        Util.printLog Util.LogTypecheck "Typechecking REPL input"

      exprType <-
        case Dhall.typeWithContextBounded nbytes (contextWithIt env) loaded of
          Left  e -> liftIO (wrap (throwIO e))
          Right a -> return a

      prepared <- prepareQuoted exprType
      return (False, prepared)

    _ -> do
      exprType <-
        typeCheck loaded

      prepared <- prepareQuoted (QuotedComplete exprType)
      return (True, prepared)


normalize
  :: ( MonadIO m, MonadState Env m )
  => Dhall.Expr Dhall.Src Void -> m ( Dhall.Expr t Void )
normalize e = do
  env <- get

  when (Dhall._logNF (envLogFlags env)) $
      Util.printLog Util.LogNF "Normalizing REPL input"

  return (Dhall.normalizeWithContext (contextWithIt env) e)

typeCheck
  :: ( MonadIO m, MonadState Env m )
  => Dhall.Expr Dhall.Src Void -> m ( Dhall.Expr Dhall.Src Void )
typeCheck expression = do
  env <- get

  when (Dhall._logTypecheck (envLogFlags env)) $
      Util.printLog Util.LogTypecheck "Typechecking REPL input"

  let wrap = whenExplaining (explain env)

  -- Allocation and time limits belong to the surrounding command, not to
  -- this check.  Re-arming here would reset a counter the command already
  -- started, and disarming afterwards would drop the limit for later work.
  liftIO $
    case Dhall.typeWithContext (contextWithIt env) expression of
      Left  e -> wrap (throwIO e)
      Right a -> return a

-- Split on the first '=' if there is any
parseAssignment :: String -> Either String (String, String)
parseAssignment str
  | (var, '=' : expr) <- break (== '=') str
  = Right (trim var, expr)
  | otherwise
  = Left (trim str)

addBinding :: ( MonadFail m, MonadIO m, MonadState Env m ) => String -> m ()
addBinding string = do
  prepared <-
    applyWorkLimits (\env -> State.runStateT (addBindingPrepare string) env)
  publishOutput True prepared

addBindingPrepare
  :: ( MonadFail m, MonadIO m, MonadState Env m )
  => String -> m PreparedOutput
addBindingPrepare string = do
  let parseBinding =
          Parser.Expression.letBinding
              (Parser.Expression.parsers
                  (Megaparsec.try Parser.Expression.import_)
              )

  let input = "let " <> Text.pack string

  Syntax.Binding{ variable, annotation, value } <- case Megaparsec.parse (unParser parseBinding) "(input)" input of
      Left  _       -> Fail.fail ":let should be of the form `:let x [: T] = y`"
      Right binding -> return binding

  (resolved, bindingType) <- case annotation of
      Just (_, unresolvedType) -> do
          let annotated = Syntax.Annot value unresolvedType

          resolved <- loadHere annotated

          _ <- typeCheck resolved

          bindingType <- loadHere unresolvedType

          return (resolved, bindingType)
      _ -> do
          resolved <- loadHere value

          bindingType <- typeCheck resolved

          return (resolved, bindingType)

  modify
    ( \e ->
        -- Evaluate in the context that includes implicit `it`, then store
        -- that value among named bindings only. `:let x = it` captures the
        -- current `it`, and later implicit results do not accumulate in the
        -- named context. `quoteCheckedValue` builds the syntax when
        -- `bindingExpr` is demanded: `:save` and completion force it, and
        -- later uses of the name reuse the stored value.
        let context =
                contextWithIt e

            checked =
                Dhall.evaluateAlreadyChecked context bindingType resolved

            bindingExpr =
                Dhall.quoteCheckedValue context checked

            ctx' =
                Dhall.extendCheckedBinding variable checked (envContext e)
        in
        e { envBindings =
              Dhall.Context.insert
                variable
                Binding{ bindingType, bindingExpr }
                ( envBindings e )
          , envContext = ctx'
          }
    )

  prepareQuoted (QuotedComplete (Expr.Annot (Expr.Var (Dhall.V variable 0)) bindingType))

clearBindings :: (MonadFail m, MonadState Env m) => String -> m ()
clearBindings _ = modify adapt
  where
    -- Named bindings are cleared. Implicit `it` stays in `envIt`, matching
    -- the REPL before #2855.
    adapt (Env {..}) =
      Env
        { envBindings = Dhall.Context.empty
        , envContext = Dhall.emptyTypingContext
        , ..
        }

hashBinding :: ( MonadFail m, MonadIO m, MonadState Env m ) => String -> m ()
hashBinding src = do
  hashed <-
    applyWorkLimits (\env -> State.runStateT (hashBindingPrepare src) env)
  publishOutput False (PreparedText hashed)

hashBindingPrepare :: ( MonadFail m, MonadIO m, MonadState Env m ) => String -> m Text
hashBindingPrepare src = do
  loadedExpression <- parseAndLoad src

  _ <- typeCheck loadedExpression

  -- Hashing needs the complete normal form.  The interactive output cap
  -- does not apply, and quoting is not cut short.
  normalizedExpression <- normalize loadedExpression

  let hashed =
        hashExpressionToCode (Dhall.Core.alphaNormalize normalizedExpression)

  _ <- liftIO (evaluate (Text.length hashed))

  return hashed

saveFilePrefix :: FilePath
saveFilePrefix = ".dhall-repl"

-- | Find the index for the current _active_ dhall save file
currentSaveFileIndex :: MonadIO m => m (Maybe Int)
currentSaveFileIndex = do
  files <- liftIO $ getDirectoryContents "."

  let parseIndex file
        | saveFilePrefix `isPrefixOf` file
        , '-':index <- drop (length saveFilePrefix) file
        , [(x, "")] <- reads index -- safe version of read
        = Just x

        | otherwise
        = Nothing

  pure $ case mapMaybe parseIndex files of
    [] -> Nothing
    xs -> Just $ maximum xs

-- | Find the name for the current _active_ dhall save file
currentSaveFile :: MonadIO m => m (Maybe FilePath)
currentSaveFile =
  (fmap . fmap) (\i -> saveFilePrefix <> "-" <> show i) currentSaveFileIndex

-- | Find the name for the next dhall save file
nextSaveFile :: MonadIO m => m FilePath
nextSaveFile = do
  mIndex <- currentSaveFileIndex

  let nextIndex = maybe 0 succ mIndex

  pure $ saveFilePrefix <> "-" <> show nextIndex

loadBinding :: String -> Repl ()
loadBinding "" = do
  mFile <- currentSaveFile

  case mFile of
    Just file -> loadBinding file
    Nothing   ->
      Fail.fail $ ":load couldn't find any `" <> saveFilePrefix <> "-*` files"

loadBinding file = do
  -- Read commands from the save file
  -- Some commands can span multiple lines, only the first line will start with
  -- the optionsPrefix
  loadedLines <- lines <$> liftIO (readFile file)

  let -- Group lines that belong to the same command
      commands = flip groupBy loadedLines $ \_prev next ->
        not $ [optionsPrefix] `isPrefixOf` next

      runCommand line@(words -> (c:cmd):_)
        | c == optionsPrefix
        = case lookup cmd options of
            Just action -> action (drop (1 + length cmd + 1) line)
            Nothing -> Fail.fail $
              ":load unexpected command `" <> cmd <> "` in file `" <> file <> "`"
      runCommand _ = Fail.fail $
        ":load expects `" <> file <> "` to contain a command"

  env0 <- get

  -- Discard successful command output, but keep the previous context if a
  -- replayed command fails.  Work-limit errors must not be swallowed.
  modify (\e -> e { outputHandle = Nothing, replaying = True })

  outcome <- tryRepl (forM_ commands (runCommand . unlines))

  case outcome of
    Left err -> do
      put env0
      liftIO (throwIO (err :: SomeException))
    Right () -> do
      modify (\e -> e { outputHandle = outputHandle env0, replaying = False })
      writeOutputHandle $ "Loaded `" <> Text.pack file <> "`\n"

saveBinding :: ( MonadFail m, MonadIO m, MonadState Env m ) => Either String (String, String) -> m ()
saveBinding assignment = do
  (file, serialized, success) <-
    applyWorkLimits (\env -> State.runStateT (serializeSave assignment) env)

  liftIO (AtomicWrite.LazyText.atomicWriteFile file (Lazy.Text.fromStrict serialized))

  writeOutputHandle success

serializeSave
  :: ( MonadFail m, MonadIO m, MonadState Env m )
  => Either String (String, String)
  -> m (FilePath, Text, Text)
-- Save all the bindings into a context save file
serializeSave (Left "") = do
  file <- nextSaveFile

  serializeSave (Left file)

-- Save all the bindings into `file`
serializeSave (Left file) = do
  env <- get

  let bindings
        = reverse
        . (fmap . fmap) bindingExpr
        . Dhall.Context.toList
        $ envBindings env

  serialized <-
    fmap Text.concat $
      forM bindings $ \(name, expr) -> do
        let doc = Dhall.Pretty.Internal.prettyLabel name
            label = Dhall.Pretty.Internal.docToStrictText doc
        rendered <- serializeComplete expr
        return (":let " <> label <> " = " <> rendered <> "\n")

  -- Force the whole document before the destination is opened.
  _ <- liftIO (evaluate (Text.length serialized))

  return (file, serialized, "Context saved to `" <> Text.pack file <> "`\n")

-- Save a single expression to `file`
serializeSave (Right (file, src)) = do
  loadedExpression <- parseAndLoad src

  _ <- typeCheck loadedExpression

  -- A save file is a complete serialization, not an interactive display.
  -- The output cap and CSE stay off this path.
  normalizedExpression <- normalize loadedExpression

  rendered <- serializeComplete normalizedExpression

  let serialized = rendered <> "\n"

  _ <- liftIO (evaluate (Text.length serialized))

  return (file, serialized, "Expression saved to `" <> Text.pack file <> "`\n")

-- | Render a complete expression for a save file.  Display limits do not
-- apply: a truncated or CSE-rewritten save would not reload as the same
-- value.
serializeComplete
  :: (Pretty.Pretty a, Ord a, MonadIO m, MonadState Env m)
  => Dhall.Expr Src a
  -> m Text
serializeComplete expr = do
  Env { characterSet } <- get
  let doc = Dhall.Pretty.prettyCharacterSet characterSet expr
      rendered = Dhall.Pretty.Internal.docToStrictText doc
  _ <- liftIO (evaluate (Text.length rendered))
  return rendered

setOption :: ( MonadIO m, MonadState Env m ) => String -> m ()
setOption "--explain" =
  modify (\e -> e { explain = True })
setOption _ =
  writeOutputHandle ":set should be of the form `:set <command line option>`"

unsetOption :: ( MonadIO m, MonadState Env m ) => String -> m ()
unsetOption "--explain" =
  modify (\e -> e { explain = False })
unsetOption _ =
  writeOutputHandle ":unset should be of the form `:unset <command line option>`"

quitMessage :: String
quitMessage = "Goodbye."

cmdQuit :: ( MonadIO m, MonadState Env m ) => String -> m ()
cmdQuit _ = do
  liftIO (putStrLn quitMessage)
  liftIO (throwIO Interrupt)

help
  :: ( MonadFail m, MonadIO m, MonadState Env m )
  => HelpOptions m -> String -> m ()
help hs _ = do
  liftIO (putStrLn "Type any expression to normalize it or use one of the following commands:")
  forM_ hs $ \h -> do
    let name = helpOptionName h
        syntax = helpOptionSyntax h
        doc = helpOptionDoc h
    liftIO (putStrLn (":" <> name <> " " <> syntax))
    liftIO (putStrLn ("    " <> doc))

optionsPrefix :: Char
optionsPrefix = ':'

trim :: String -> String
trim = dropWhile isSpace . dropWhileEnd isSpace

data HelpOption m = HelpOption
  { helpOptionName :: String
  , helpOptionSyntax :: String
  , helpOptionDoc :: String
  , helpOptionFunction :: Repline.Cmd m
  }

type HelpOptions m = [HelpOption m]

helpOptions :: HelpOptions Repl
helpOptions =
  [ HelpOption
      "help"
      ""
      "Print help text and describe options"
      (dontCrash . help helpOptions)
  , HelpOption
      "paste"
      ""
      "Start a multi-line input. Submit with <Ctrl-D>"
      (error "Dhall.Repl.helpOptions: Unreachable")
  , HelpOption
      "type"
      "EXPRESSION"
      "Infer the type of an expression"
      (dontCrash . typeOf)
  , HelpOption
      "hash"
      "EXPRESSION"
      "Hash the normalized value of an expression"
      (dontCrash . hashBinding)
  , HelpOption
      "let"
      "IDENTIFIER = EXPRESSION"
      "Assign an expression to a variable"
      (dontCrash . addBinding)
  , HelpOption
      "clear"
      ""
      "Clear all bound variables"
      (dontCrash . clearBindings)
  , HelpOption
      "load"
      "[FILENAME]"
      "Load bound variables from a file"
      (dontCrash . loadBinding . trim)
  , HelpOption
      "save"
      "[FILENAME | FILENAME = EXPRESSION]"
      "Save bound variables or a given expression to a file"
      (dontCrash . saveBinding . parseAssignment)
  , HelpOption
      "set"
      "OPTION"
      "Set an option. Currently supported: --explain"
      (dontCrash . setOption . trim)
  , HelpOption
      "unset"
      "OPTION"
      "Unset an option"
      (dontCrash . unsetOption . trim)
  , HelpOption
      "quit"
      ""
      "Exit the REPL"
      cmdQuit
  ]

options :: Repline.Options Repl
options = (\h -> (helpOptionName h, helpOptionFunction h)) <$> helpOptions

completer
  :: (Monad m, MonadFail m, MonadIO m, MonadState Env m)
  => Repline.CompleterStyle m
completer =
  Repline.Prefix
    (Haskeline.completeWordWithPrev (Just '\\') separators completeFunc)
    []
  where
    -- Separators that can be found on the left of something we want to
    -- autocomplete
    separators :: String
    separators = " \t[(,=+*&|}#?>:"

completeFunc
  :: (Monad m, MonadFail m, MonadIO m, MonadState Env m)
  => String -> String -> m [Completion]
completeFunc reversedPrev word

  -- Complete commands
  | reversedPrev == ":"
  = pure . listCompletion $ fst <$> (options :: Repline.Options Repl)

  -- Complete load command
  | reversedPrev == reverse ":load "
  = Haskeline.listFiles word

  -- Complete file paths
  | any (`isPrefixOf` word) [ "/", "./", "../", "~/" ]
  = Haskeline.listFiles word

  -- Complete environment variables
  | reverse "env:" `isPrefixOf` reversedPrev
  = listCompletion . fmap fst <$> liftIO getEnvironment

  -- Complete record fields and union alternatives
  | var : subFields <- Text.split (== '.') (Text.pack word)
  , not $ null subFields
  = do
    Env { envBindings } <- get

    case Dhall.Context.lookup var 0 envBindings of

      Nothing -> pure []

      Just binding -> do
        let candidates = algebraicComplete subFields (bindingExpr binding)
        pure $ listCompletion (Text.unpack . (var <>) <$> candidates)

  -- Complete variables in scope and all reserved identifiers
  | otherwise
  = do
    Env { envBindings } <- get

    let vars     = map fst $ Dhall.Context.toList envBindings
        reserved = Data.HashSet.toList Dhall.Core.reservedIdentifiers

    pure . listCompletion . map Text.unpack . nub $ vars ++ reserved

  where
    listCompletion = map simpleCompletion . filter (word `isPrefixOf`)

    algebraicComplete
        :: [Text.Text] -> Dhall.Expr Dhall.Src Void -> [Text.Text]
    algebraicComplete subFields expr =
      let keys = fmap ("." <>) . Map.keys

          withMap m =
              case subFields of
                  [] -> keys m
                  -- Stop on last subField (we care about the keys at this level)
                  [_] -> keys m
                  f:fs ->
                      case Map.lookup f m of
                          Nothing ->
                              []
                          Just Nothing ->
                              keys m
                          Just (Just e) ->
                              fmap (("." <> f) <>) (algebraicComplete fs e)

      in  case expr of
            Dhall.Core.RecordLit    m -> withMap (fmap (Just . Dhall.Core.recordFieldValue) m)
            Dhall.Core.Union        m -> withMap m
            _                         -> []


greeter :: MonadIO m => m ()
greeter =
  let version = Meta.dhallVersionString
      message = "Welcome to the Dhall v" <> version <> " REPL! Type :help for more information."
  in liftIO (putStrLn message)

finaliser :: MonadIO m => m Repline.ExitDecision
finaliser = do
  liftIO (putStrLn quitMessage)
  pure Repline.Exit

dontCrash :: Repl () -> Repl ()
dontCrash m = do
  Env { replaying } <- get
  if replaying
    then m
    else
      catchAll m $ \e ->
        case fromException e of
          Just (ReplWorkLimit reason) ->
            liftIO (putStrLn (Text.unpack (workLimitMessage reason)))
          Nothing ->
            liftIO (putStrLn (displayException e))

tryRepl :: Repl a -> Repl (Either SomeException a)
tryRepl action =
  catchAll (Right <$> action) (return . Left)

catchAll :: Repl a -> (SomeException -> Repl a) -> Repl a
catchAll =
#if MIN_VERSION_haskeline(0,8,0)
  Control.Monad.Catch.catch
#else
  System.Console.Haskeline.MonadException.catch
#endif

writeOutputHandle :: (MonadIO m, MonadState Env m) => Text -> m ()
writeOutputHandle txt = do
  Env { outputHandle } <- get

  case outputHandle of
    Just handle -> liftIO $ Text.IO.hPutStrLn handle txt
    Nothing     -> pure ()

-- | A finished REPL document, forced under the work limits and written
--   afterwards so an interrupt cannot leave a stdout prefix.
data PreparedOutput
  = PreparedLines [Text]
  | PreparedDoc (Doc Ann)
  | PreparedText Text

prepareQuoted
  :: (Pretty.Pretty a, Ord a, MonadState Env m, MonadIO m)
  => Quoted (Dhall.Expr Src a) -> m PreparedOutput
prepareQuoted quoted = do
  Env { characterSet, replLimits = ReplLimits { replMaxOutputSize, replCSE } } <- get

  case quoted of
    QuotedCut -> do
      let marker = cutoffDisplay replMaxOutputSize <> "\n"
      _ <- liftIO (evaluate (Text.length marker))
      return
        (PreparedLines
            [ marker
            , "Error: output exceeded --max-output-size\n"
            ])
    QuotedComplete expr -> do
      let displayed = Dhall.Core.prettyWithCSEUsing characterSet replCSE expr
          doc = Dhall.Pretty.prettyCharacterSet characterSet displayed

      case replMaxOutputSize of
        Nothing -> do
          liftIO (forceDoc doc)
          return (PreparedDoc doc)

        Just nbytes ->
          case prettyBounded nbytes doc of
            Truncated text -> do
              _ <- liftIO (evaluate (Text.length text))
              return
                (PreparedLines
                    [ text
                    , "Error: output exceeded --max-output-size\n"
                    ])

            Complete _ -> do
              liftIO (forceDoc doc)
              return (PreparedDoc doc)

forceDoc :: Doc Ann -> IO ()
forceDoc doc =
  evaluate
    (Text.length
        (Dhall.Pretty.Internal.docToStrictText doc))
    >> return ()

publishOutput
  :: (MonadIO m, MonadState Env m)
  => Bool -> PreparedOutput -> m ()
publishOutput spaced prepared = do
  when spaced (writeOutputHandle "")
  publishPrepared prepared
  when spaced (writeOutputHandle "")

publishPrepared
  :: (MonadIO m, MonadState Env m)
  => PreparedOutput -> m ()
publishPrepared (PreparedLines texts) =
  mapM_ writeOutputHandle texts
publishPrepared (PreparedDoc doc) = do
  Env { outputHandle } <- get
  renderDoc outputHandle doc
publishPrepared (PreparedText text) =
  writeOutputHandle text

renderDoc
  :: MonadIO m
  => Maybe System.IO.Handle
  -> Doc Ann
  -> m ()
renderDoc outputHandle doc =
  case outputHandle of
    Nothing ->
      pure ()

    Just handle -> do
      let stream = Dhall.Pretty.layout doc

      supportsANSI <- liftIO (System.Console.ANSI.hSupportsANSI handle)
      let ansiStream =
              if supportsANSI
              then fmap Dhall.Pretty.annToAnsiStyle stream
              else Pretty.unAnnotateS stream

      liftIO (Pretty.renderIO handle ansiStream)
      liftIO (System.IO.hPutStrLn handle "")

secondsToMicros :: Int -> Int
secondsToMicros seconds
    | seconds <= 0 = 0
    | otherwise =
        let micros = toInteger seconds * 1000000
        in if micros > toInteger (maxBound :: Int)
            then maxBound
            else fromInteger micros
