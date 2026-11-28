module Main
( main
) where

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

import Execution (action, ensureRedirectTargetsExist, listJobs, reapJobs)
import Parsing (parseInput)
import Types (App(runApp), newEnvironment, lift)
import Utils (nullGuarded)

main :: IO ()
main = void $ runApp loop newEnvironment

loop :: App ()
loop = do
  listJobs False []
  reapJobs

  lift $ putStr "$ "
  lift $ hFlush stdout

  userInput <- lift getLine
  nullGuarded (ensureRedirectTargetsExist action) $ parseInput userInput

  when (userInput /= "exit") loop
