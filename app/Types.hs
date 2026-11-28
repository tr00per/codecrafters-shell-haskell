{-# LANGUAGE TupleSections #-}
{-# LANGUAGE InstanceSigs #-}
module Types where

import Control.Arrow (first)
import Control.Exception (bracket, try, IOException)
import Control.Monad (when, void, forM_, forM)
import Data.Char (isSpace)
import Data.Function (on)
import Data.List (groupBy, unfoldr, stripPrefix, find, maximumBy)
import Data.Maybe (catMaybes, isJust)
import System.Directory (findExecutable, getCurrentDirectory, setCurrentDirectory, doesDirectoryExist, getHomeDirectory)
import System.Exit (ExitCode(..))
import System.IO (IOMode(WriteMode, AppendMode), hFlush, stdout, withFile, hPutStrLn, Handle)
import System.Process (proc, CreateProcess(delegate_ctlc, std_out, std_err), createProcess_, waitForProcess, StdStream (Inherit, UseHandle), getPid, ProcessHandle, Pid, getProcessExitCode)

--------------------------------------------------------------------------------
-- Syntax
--------------------------------------------------------------------------------

data RedirMode = RedirectAndOverwrite | RedirectAndAppend
  deriving (Eq, Show)

redirModeToIoMode :: RedirMode -> IOMode
redirModeToIoMode RedirectAndOverwrite = WriteMode
redirModeToIoMode RedirectAndAppend    = AppendMode

data Runtime
  = Cmd { rBackground :: Bool
        , rExe :: String
        , rArgs :: [String]
        }
  | StdOut { rMode :: RedirMode
           , rPath :: String
           }
  | StdErr { rMode :: RedirMode
           , rPath :: String
           }
  deriving (Show)

runtimeStdOutRedireciton :: Runtime -> Bool
runtimeStdOutRedireciton StdOut{} = True
runtimeStdOutRedireciton _        = False

runtimeStdErrRedireciton :: Runtime -> Bool
runtimeStdErrRedireciton StdErr{} = True
runtimeStdErrRedireciton _        = False

data Token
  = Space
  | Plain String
  | SingleQuoted String
  | DoubleQuoted String
  | StdOutRedir { tMode :: RedirMode }
  | StdErrRedir { tMode :: RedirMode }
  | SendToBg
  deriving (Show)

isSendToBg :: Token -> Bool
isSendToBg SendToBg{} = True
isSendToBg _          = False

isStdOutRedir :: Token -> Bool
isStdOutRedir StdOutRedir{} = True
isStdOutRedir _             = False

isStdErrRedir :: Token -> Bool
isStdErrRedir StdErrRedir{} = True
isStdErrRedir _             = False

isNotSpaceToken :: Token -> Bool
isNotSpaceToken Space = False
isNotSpaceToken _     = True

unToken :: Token -> String
unToken Space{}          = "[space]" -- these should be removed during processing
unToken (Plain x)        = x
unToken (SingleQuoted x) = x
unToken (DoubleQuoted x) = x
unToken StdOutRedir{}    = "[stdout redir]"
unToken StdErrRedir{}    = "[stderr redir]"
unToken SendToBg{}       = "[&]"

over :: (String -> String) -> Token -> Token
over _ x@Space{}        = x
over f (Plain x)        = Plain $ f x
over f (SingleQuoted x) = SingleQuoted $ f x
over f (DoubleQuoted x) = DoubleQuoted $ f x
over f x@StdOutRedir{}  = x
over f x@StdErrRedir{}  = x
over _ x@SendToBg{}     = x

--------------------------------------------------------------------------------
-- Execution
--------------------------------------------------------------------------------

data Job
  = Job
  { jobId :: Int
  , jobHandle :: ProcessHandle
  , jobCmd :: String
  }

data Environment
  = Environment
  { jobs :: [Job]
  }

newEnvironment :: Environment
newEnvironment
  = Environment
  { jobs = []
  }

--------------------------------------------------------------------------------
-- Reinventing the wheel, because 'mtl' and 'transformers' are not included :P
-- Not to mention 'containers'...
--------------------------------------------------------------------------------

newtype App a = App { runApp :: Environment -> IO (a, Environment) }

instance Functor App where
  fmap :: (a -> b) -> App a -> App b
  fmap f app = App $ fmap (first f) . runApp app

instance Applicative App where
  pure :: a -> App a
  pure x = App $ \env -> pure (x, env)

  (<*>) :: App (a -> b) -> App a -> App b
  (<*>) fapp app = App $ \env -> do
                     (x, env') <- runApp app env
                     (f, env'') <- runApp fapp env'
                     pure (f x, env'')

instance Monad App where
  (>>=) :: App a -> (a -> App b) -> App b
  (>>=) app next = App $ \env -> do
                     (x, env') <- runApp app env
                     runApp (next x) env'

lift :: IO a -> App a
lift io = App $ \env -> (,env) <$> io

wrap :: IO () -> App ExitCode
wrap io = App $ \env -> (,env) . handler <$> try io
  where
    handler = either (const (ExitFailure 1) :: IOException -> ExitCode) (const ExitSuccess)

get :: App Environment
get = App $ \env -> pure (env, env)

using :: (Environment -> x) -> App x
using f = f <$> get

set :: Environment -> App ()
set new = App $ const $ pure ((), new)

modify :: (Environment -> Environment) -> App ()
modify f = get >>= set . f
