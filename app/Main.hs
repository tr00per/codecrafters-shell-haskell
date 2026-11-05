{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE TupleSections #-}
module Main (main) where

import Control.Exception (bracket)
import Control.Monad (when, void)
import Data.Char (isSpace)
import Data.List (groupBy, unfoldr, stripPrefix, find)
-- import Debug.Trace (traceShowId)
import System.Directory (findExecutable, getCurrentDirectory, setCurrentDirectory, doesDirectoryExist, getHomeDirectory)
import System.Exit (ExitCode)
import System.IO (IOMode(WriteMode, AppendMode), hFlush, stdout, withFile, hPutStrLn, Handle)
import System.Process (proc, CreateProcess(delegate_ctlc, std_out, std_err), createProcess_, waitForProcess, StdStream (Inherit, UseHandle))

debug :: Show a => a -> a
-- debug = traceShowId
debug = id

main :: IO ()
main = do
  putStr "$ "
  hFlush stdout

  userInput <- getLine
  nullGuarded (ensureRedirectTargetsExist action) $ parseInput userInput

  when (userInput /= "exit") main

--------------------------------------------------------------------------------
-- Syntax
--------------------------------------------------------------------------------

data RedirMode = RedirectAndOverwrite | RedirectAndAppend
  deriving (Eq, Show)

redirModeToIoMode :: RedirMode -> IOMode
redirModeToIoMode RedirectAndOverwrite = WriteMode
redirModeToIoMode RedirectAndAppend    = AppendMode

data Runtime
  = Cmd String [String]
  | StdOut { rMode :: RedirMode, rPath :: String }
  | StdErr { rMode :: RedirMode, rPath :: String }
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
  deriving (Show)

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

on :: (String -> String) -> Token -> Token
on _ x@Space{}        = x
on f (Plain x)        = Plain $ f x
on f (SingleQuoted x) = SingleQuoted $ f x
on f (DoubleQuoted x) = DoubleQuoted $ f x
on f x@StdOutRedir{}  = x
on f x@StdErrRedir{}  = x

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

    iter :: String -> Maybe (Token, String)
    iter ""                 = Nothing
    iter ('\'':rest)        = inner' rest
    iter ('"':rest)         = inner'' rest
    iter ('\\':next:rest)   = prepend next $ iter rest
    iter ('>':'>':rest)     = Just (StdOutRedir RedirectAndAppend, dropWhile isSpace rest)
    iter ('1':'>':'>':rest) = Just (StdOutRedir RedirectAndAppend, dropWhile isSpace rest)
    iter ('2':'>':'>':rest) = Just (StdErrRedir RedirectAndAppend, dropWhile isSpace rest)
    iter ('>':rest)         = Just (StdOutRedir RedirectAndOverwrite, dropWhile isSpace rest)
    iter ('1':'>':rest)     = Just (StdOutRedir RedirectAndOverwrite, dropWhile isSpace rest)
    iter ('2':'>':rest)     = Just (StdErrRedir RedirectAndOverwrite, dropWhile isSpace rest)
    iter (' ':rest)         = Just (Space, dropWhile isSpace rest)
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
simplify (t:ts) = Cmd (unToken t) (args ts) : [StdOut m p | (m, p) <- redir isStdOutRedir ts] ++  [StdErr m p | (m, p) <- redir isStdErrRedir ts]
  where
    commons = map (concatMap unToken . filter isNotSpaceToken) . filter nonEmptyGroups . groupBy plainsSeparate

    args = commons . takeWhile isArgsToken

    redir needle = modeAndPath . dropWhile (not . needle)
      where
        modeAndPath []     = []
        modeAndPath (a:as) = fmap (tMode a,) . commons . takeWhile isArgsToken $ as

    nonEmptyGroups [Space] = False
    nonEmptyGroups _       = True

    isArgsToken StdOutRedir{} = False
    isArgsToken StdErrRedir{} = False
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
prepend c (Just (word, rest)) = Just ((c:) `on` word, rest)

--------------------------------------------------------------------------------
-- Execution
--------------------------------------------------------------------------------

builtins :: [String]
builtins = ["cd", "echo", "exit", "jobs", "pwd", "type"]

action :: Runtime -> [Runtime] -> IO ()
action (Cmd "exit" _) _
  = pure ()
action (Cmd "echo" args) extras
  = outLn extras $ unwords args
action (Cmd "pwd" _) extras
  = getCurrentDirectory >>= outLn extras
action (Cmd "cd" target) extras
  | null target     = putStrLn "" -- TODO not yet
  | target == ["~"] = do
      home <- getHomeDirectory
      setCurrentDirectory home
  | otherwise       = do
      let path = unwords target
      exists <- doesDirectoryExist path
      if exists
        then setCurrentDirectory path
        else errLn extras $ "cd: " <> path <> ": No such file or directory"
action (Cmd "type" args) extras
  = let what = unwords args in
    if what `elem` builtins
    then outLn extras $ what <> " is a shell builtin"
    else external args (\cmd -> errLn extras $ cmd <> ": not found") (\p -> outLn extras $ what <> " is " <> p)
action (Cmd "jobs" _) _
  = pure ()
action (Cmd exe args) extras
  = external [exe] (\cmd -> errLn extras $ cmd <> ": command not found") (\_ -> void $ runExternal exe args extras)

ensureRedirectTargetsExist :: (Runtime -> [Runtime] -> IO ()) -> Runtime -> [Runtime] -> IO ()
ensureRedirectTargetsExist go cmd extras = do
  maybe skip touch $ find runtimeStdOutRedireciton extras
  maybe skip touch $ find runtimeStdErrRedireciton extras
  go cmd extras

  where
    skip = pure ()
    touch = flip appendFile "" . rPath

outLn :: [Runtime] -> String -> IO ()
outLn (find runtimeStdOutRedireciton -> Just (StdOut mode path)) message = withFile path (redirModeToIoMode mode) (`hPutStrLn` message)
outLn _                                                          message = putStrLn message

errLn :: [Runtime] -> String -> IO ()
errLn (find runtimeStdErrRedireciton -> Just (StdErr mode path)) message = withFile path (redirModeToIoMode mode) (`hPutStrLn` message)
errLn _                                                          message = putStrLn message

external :: [String] -> (String -> IO ()) -> (FilePath -> IO ()) -> IO ()
external []      _ _ = putStrLn ""
external (cmd:_) f r = do
  exe <- findExecutable cmd
  case exe of
    Nothing -> f cmd
    Just p  -> r p

runExternal :: String -> [String] -> [Runtime] -> IO ExitCode
runExternal cmd args extras = do
  let stdoutRedirect = find runtimeStdOutRedireciton extras
      stderrRedirect = find runtimeStdErrRedireciton extras
  run (redirect stdoutRedirect) (redirect stderrRedirect)

  where
    run :: ((StdStream -> IO ExitCode) -> IO ExitCode) -> ((StdStream -> IO ExitCode) -> IO ExitCode) -> IO ExitCode
    run out err
      = out $ \stdout -> err $ \stderr -> do
          (_,_,_,p) <- createProcess_ ("runExternal: " <> cmd) (proc cmd args) { std_out = stdout, std_err = stderr, delegate_ctlc = True }
          waitForProcess p

    redirect :: Maybe Runtime -> (StdStream -> IO ExitCode) -> IO ExitCode
    redirect Nothing      f = f Inherit
    redirect (Just redir) f = withFile (rPath redir) (redirModeToIoMode $ rMode redir) (f . UseHandle)

--------------------------------------------------------------------------------
-- Utils
--------------------------------------------------------------------------------

nullGuarded :: (a -> [a] -> IO ()) -> [a] -> IO ()
nullGuarded _ []     = pure ()
nullGuarded a (x:xs) = a x xs

-- | From the "extra" package, Data.List.Extra
replace :: Eq a => [a] -> [a] -> [a] -> [a]
replace [] to xs = go xs
    where go [] = to
          go (x:xs) = to ++ x : go xs
replace from to xs | Just xs <- stripPrefix from xs = to ++ replace from to xs
replace from to (x:xs) = x : replace from to xs
replace from to [] = []
