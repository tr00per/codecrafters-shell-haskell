{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE NamedFieldPuns #-}
module Main (main) where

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

debug :: Show a => a -> a
-- debug = traceShowId
debug = id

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
-- Parsing
--------------------------------------------------------------------------------

-- | Messy input parsing, but suprisingly it works so far
--   Parsec is not available in this exercise :P
parseInput :: String -> [Runtime]
parseInput = debug . simplify . debug . unfoldr (debug . iter) . removeDoubles
  where
    removeDoubles :: String -> String
    removeDoubles = replace "\'\'" "" . replace "\"\"" ""

    skipWS = dropWhile isSpace

    iter :: String -> Maybe (Token, String)
    iter ""                 = Nothing
    iter ('\'':rest)        = inner' rest
    iter ('"':rest)         = inner'' rest
    iter ('\\':next:rest)   = prepend next $ iter rest
    iter ('>':'>':rest)     = Just (StdOutRedir RedirectAndAppend, skipWS rest)
    iter ('1':'>':'>':rest) = Just (StdOutRedir RedirectAndAppend, skipWS rest)
    iter ('2':'>':'>':rest) = Just (StdErrRedir RedirectAndAppend, skipWS rest)
    iter ('>':rest)         = Just (StdOutRedir RedirectAndOverwrite, skipWS rest)
    iter ('1':'>':rest)     = Just (StdOutRedir RedirectAndOverwrite, skipWS rest)
    iter ('2':'>':rest)     = Just (StdErrRedir RedirectAndOverwrite, skipWS rest)
    iter ('&':rest)         = Just (SendToBg, skipWS rest)
    iter (' ':rest)         = Just (Space, skipWS rest)
    iter (c:rest)           = let (word, andThen) = breakWithExcape isSpaceOrQuote rest
                              in Just (Plain $ c:word, andThen)

    inner' :: String -> Maybe (Token, String)
    inner' ""          = Nothing -- TODO mismatched quotes handling
    inner' ('\'':rest) = iter rest
    inner' (c:rest)    = let (word, andThen) = break isSingleQuote rest
                         in Just (SingleQuoted $ c:word, skipFirstIf isSingleQuote andThen)

    inner'' :: String -> Maybe (Token, String)
    inner'' ""               = Nothing -- TODO mismatched quotes handling
    inner'' ('"':rest)       = iter rest
    inner'' ('\\':next:rest) = prepend next $ inner'' rest
    inner'' (c:rest)         = let (word, andThen) = breakWithExcape isDoubleQuote rest
                               in Just (DoubleQuoted $ c:word, skipFirstIf isDoubleQuote andThen)

simplify :: [Token] -> [Runtime]
simplify []     = []
simplify (t:ts) = Cmd shouldSendToBg (unToken t) (args ts) : [StdOut m p | (m, p) <- redir isStdOutRedir ts] ++  [StdErr m p | (m, p) <- redir isStdErrRedir ts]
  where
    commons = map (concatMap unToken . filter isNotSpaceToken) . filter nonEmptyGroups . groupBy plainsSeparate

    args = commons . takeWhile isArgsToken

    redir needle = modeAndPath . dropWhile (not . needle)
      where
        modeAndPath []     = []
        modeAndPath (a:as) = fmap (tMode a,) . commons . takeWhile isArgsToken $ as

    shouldSendToBg = any isSendToBg ts

    nonEmptyGroups [Space] = False
    nonEmptyGroups _       = True

    isArgsToken StdOutRedir{} = False
    isArgsToken StdErrRedir{} = False
    isArgsToken SendToBg      = False
    isArgsToken _             = True

    plainsSeparate _       Space{}        = False
    plainsSeparate Plain{} Plain{}        = False
    plainsSeparate SingleQuoted{} Plain{} = False
    plainsSeparate DoubleQuoted{} Plain{} = False
    plainsSeparate _             _        = True

breakWithExcape :: (Char -> Bool) -> String -> (String, String)
breakWithExcape _ xs@[] = (xs, xs)
breakWithExcape p xxs@(x:xs)
  | x == '\\' = let (next,rest) = splitAt 1 xs
                    (ys,zs) = breakWithExcape p rest
                in (next ++ ys, zs)
  | p x       = ([],xxs)
  | otherwise = let (ys,zs) = breakWithExcape p xs
                in (x:ys, zs)

isSpaceOrQuote :: Char -> Bool
isSpaceOrQuote ' '  = True
isSpaceOrQuote '\'' = True
isSpaceOrQuote '"'  = True
isSpaceOrQuote _    = False

isSingleQuote :: Char -> Bool
isSingleQuote '\'' = True
isSingleQuote _    = False

isDoubleQuote :: Char -> Bool
isDoubleQuote '"' = True
isDoubleQuote _   = False

skipFirstIf :: (Char -> Bool) -> String -> String
skipFirstIf _ "" = ""
skipFirstIf check whole@(c:rest)
  | check c   = rest
  | otherwise = whole

prepend :: Char -> Maybe (Token, String) -> Maybe (Token, String)
prepend c Nothing             = Just (Plain $ c:"", "")
prepend c (Just (word, rest)) = Just ((c:) `over` word, rest)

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

--------------------------------------------------------------------------------
-- Reinventing the wheel, because 'mtl' and 'transformers' are not included :P
-- Not to mention 'containers'...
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
