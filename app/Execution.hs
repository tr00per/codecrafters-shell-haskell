{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE NamedFieldPuns #-}
module Execution
( action
, ensureRedirectTargetsExist
, listJobs
, reapJobs
) where

import Control.Arrow (first)
import Control.Exception (bracket, try, IOException)
import Control.Monad (when, void, forM_, forM)
import Data.Char (isSpace)
import Data.Function (on)
import Data.List (groupBy, unfoldr, stripPrefix, find, maximumBy)
import Data.Maybe (catMaybes, isJust)
-- import Debug.Trace (traceShowId)
import System.Directory (findExecutable, getCurrentDirectory, setCurrentDirectory, doesDirectoryExist, getHomeDirectory)
import System.Exit (ExitCode(..))
import System.IO (IOMode(WriteMode, AppendMode), hFlush, stdout, withFile, hPutStrLn, Handle)
import System.Process (proc, CreateProcess(delegate_ctlc, std_out, std_err), createProcess_, waitForProcess, StdStream (Inherit, UseHandle), getPid, ProcessHandle, Pid, getProcessExitCode)

import Types

debug :: Show a => a -> a
-- debug = traceShowId
debug = id

--------------------------------------------------------------------------------
-- Execution
--------------------------------------------------------------------------------

type Extras = [Runtime]

builtins :: [String]
builtins = ["cd", "echo", "exit", "jobs", "pwd", "type"]

action :: Runtime -> Extras -> App ExitCode
action (Cmd _ "exit" _) _
  = pure ExitSuccess
action (Cmd _ "echo" args) extras
  = wrap $ outLn extras $ unwords args
action (Cmd _ "pwd" _) extras
  = wrap $ getCurrentDirectory >>= outLn extras
action (Cmd _ "cd" target) extras
  | null target     = wrap $ putStrLn "" -- TODO not yet
  | target == ["~"] = wrap $ do
      home <- getHomeDirectory
      setCurrentDirectory home
  | otherwise       = wrap $ do
      let path = unwords target
      exists <- doesDirectoryExist path
      if exists
        then setCurrentDirectory path
        else errLn extras $ "cd: " <> path <> ": No such file or directory"
action (Cmd _ "type" args) extras
  = let what = unwords args in
    if what `elem` builtins
    then wrap $ outLn extras $ what <> " is a shell builtin"
    else withExternal args failure (success what)
  where
    failure cmd = errLn extras $ cmd <> ": not found"
    success what p = outLn extras (what <> " is " <> p) >> pure (Right ExitSuccess)
action (Cmd _ "jobs" _) extras
  = do
    listJobs True extras
    reapJobs
    pure ExitSuccess
action (Cmd bg exe args) extras
  = withExternal (exe:args) failure runner
  where
    failure cmd = errLn extras $ cmd <> ": command not found"
    runner _ = runExternal bg exe args extras

ensureRedirectTargetsExist :: (Runtime -> Extras -> App ExitCode) -> Runtime -> Extras -> App ExitCode
ensureRedirectTargetsExist go cmd extras = do
  lift $ maybe skip touch $ find runtimeStdOutRedireciton extras
  lift $ maybe skip touch $ find runtimeStdErrRedireciton extras
  go cmd extras

  where
    skip = pure ()
    touch = flip appendFile "" . rPath

outLn :: Extras -> String -> IO ()
outLn (find runtimeStdOutRedireciton -> Just (StdOut mode path)) message = withFile path (redirModeToIoMode mode) (`hPutStrLn` message)
outLn _                                                          message = putStrLn message

errLn :: Extras -> String -> IO ()
errLn (find runtimeStdErrRedireciton -> Just (StdErr mode path)) message = withFile path (redirModeToIoMode mode) (`hPutStrLn` message)
errLn _                                                          message = putStrLn message

withExternal :: [String] -> (String -> IO ()) -> (FilePath -> IO HandleOrExit) -> App ExitCode
withExternal []              _ _ = wrap $ putStrLn ""
withExternal cmdLine@(cmd:_) f r = do
  exe <- lift $ findExecutable cmd
  case exe of
    Nothing -> lift (f cmd) >> pure (ExitFailure 1)
    Just p  -> do
               result <- lift $ r p
               case result of
                 Right code  -> pure code
                 Left handle -> do
                                mpid <- lift $ getPid handle
                                jobId <- nextJob
                                let jobIdPrefix pid = "[" <> show jobId <> "] " <> show pid
                                lift $ putStrLn $ maybe "[TODO]" jobIdPrefix mpid
                                let newJob = Job jobId handle (unwords cmdLine)
                                modify $ \env -> env { jobs = newJob : jobs env
                                                     }
                                pure ExitSuccess

runExternal :: Bool -> String -> [String] -> Extras -> IO HandleOrExit
runExternal bg cmd args extras = do
  let stdoutRedirect = find runtimeStdOutRedireciton extras
      stderrRedirect = find runtimeStdErrRedireciton extras
  run (redirect stdoutRedirect) (redirect stderrRedirect)

  where
    run :: ((StdStream -> IO HandleOrExit) -> IO HandleOrExit) -> ((StdStream -> IO HandleOrExit) -> IO HandleOrExit) -> IO HandleOrExit
    run out err
      = out $ \stdout -> err $ \stderr -> do
          (_,_,_,ph) <- createProcess_ ("runExternal: " <> cmd) (proc cmd args) { std_out = stdout, std_err = stderr, delegate_ctlc = True }
          if bg
            then pure $ Left ph
            else Right <$> waitForProcess ph

    redirect :: Maybe Runtime -> (StdStream -> IO r) -> IO r
    redirect Nothing      f = f Inherit
    redirect (Just redir) f = withFile (rPath redir) (redirModeToIoMode $ rMode redir) (f . UseHandle)

type HandleOrExit = Either ProcessHandle ExitCode

listJob :: Maybe ExitCode -> (Int, Job) -> IO String
listJob mcode (idx, Job {jobId, jobCmd}) = do
  pure $ unwords [ "[" <> show jobId <> "]" <> latest
                 , statusLine mcode
                 , jobCmd <> maybe  " &" (const "") mcode
                 ]
  where
    statusLine = maybe "Running                " (const "Done                   ")
    latest
      | idx == 0  = "+ "
      | idx == 1  = "- "
      | otherwise = "  "

nextJob :: App Int
nextJob = do
  js <- using jobs
  pure $ 1 + maxOrDefault js
  where
    maxOrDefault [] = 0
    maxOrDefault xs = maximum $ map jobId xs

listJobs :: Bool -> Extras -> App ()
listJobs showAll extras = do
  js <- using jobs
  forM_ (reverse $ zip [0..] js) $ \j -> lift $ do
    mcode <- getProcessExitCode $ jobHandle $ snd j
    when (showAll || isJust mcode) $ listJob mcode j >>= outLn extras

reapJobs :: App ()
reapJobs = do
  js <- using jobs
  js' <- lift $ forM js $ \job -> do
           mcode <- getProcessExitCode $ jobHandle job
           pure $ maybe (Just job) (const Nothing) mcode
  modify $ \env -> env { jobs = catMaybes js' }
