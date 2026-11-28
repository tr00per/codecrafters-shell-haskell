module Utils where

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
-- Utils
--------------------------------------------------------------------------------

nullGuarded :: Applicative m => (a -> [a] -> m ExitCode) -> [a] -> m ExitCode
nullGuarded _ []     = pure ExitSuccess
nullGuarded a (x:xs) = a x xs

-- | From the "extra" package, Data.List.Extra
replace :: Eq a => [a] -> [a] -> [a] -> [a]
replace [] to xs = go xs
  where go [] = to
        go (x:xs) = to ++ x : go xs
replace from to xs | Just xs <- stripPrefix from xs = to ++ replace from to xs
replace from to (x:xs) = x : replace from to xs
replace from to [] = []
