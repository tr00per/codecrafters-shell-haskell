{-# LANGUAGE ViewPatterns #-}
module Main (main) where

import Control.Exception (bracket)
import Control.Monad (when, void)
import Data.Char (isSpace)
import Data.List (groupBy, unfoldr, stripPrefix, find)
-- import Debug.Trace (traceShowId)
import System.Directory (findExecutable, getCurrentDirectory, setCurrentDirectory, doesDirectoryExist, getHomeDirectory)
import System.Exit (ExitCode)
import System.IO (IOMode(WriteMode), hFlush, stdout, withFile, hPutStrLn)
import System.Process (proc, CreateProcess(delegate_ctlc, std_out), createProcess_, waitForProcess, StdStream (Inherit, UseHandle))

debug :: Show a => a -> a
-- debug = traceShowId
debug = id

main :: IO ()
main = do
  putStr "$ "
  hFlush stdout

  userInput <- getLine
  nullGuarded action $ parseInput userInput

  when (userInput /= "exit") main

--------------------------------------------------------------------------------
-- Syntax
--------------------------------------------------------------------------------

data Runtime
  = Cmd String [String]
  | StdOut String
  deriving (Show)

runtimeStdOutRedireciton :: Runtime -> Bool
runtimeStdOutRedireciton StdOut{} = True
runtimeStdOutRedireciton _        = False

data Token
  = Space
  | Plain String
  | SingleQuoted String
  | DoubleQuoted String
  | StdOutRedir
  deriving (Show)

isNotSpaceToken :: Token -> Bool
isNotSpaceToken Space = False
isNotSpaceToken _     = True

unToken :: Token -> String
unToken Space            = "[space]" -- these should be removed during processing
unToken (Plain x)        = x
unToken (SingleQuoted x) = x
unToken (DoubleQuoted x) = x
unToken StdOutRedir      = "[stdout redir]"

on :: (String -> String) -> Token -> Token
on _ Space            = Space
on f (Plain x)        = Plain $ f x
on f (SingleQuoted x) = SingleQuoted $ f x
on f (DoubleQuoted x) = DoubleQuoted $ f x
on f StdOutRedir      = StdOutRedir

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
    iter ""               = Nothing
    iter ('\'':rest)      = inner' rest
    iter ('"':rest)       = inner'' rest
    iter ('\\':next:rest) = prepend next $ iter rest
    iter ('>':rest)       = Just (StdOutRedir, dropWhile isSpace rest)
    iter ('1':'>':rest)   = Just (StdOutRedir, dropWhile isSpace rest)
    iter (' ':rest)       = Just (Space, dropWhile isSpace rest)
    iter (c:rest)         = let (word, andThen) = breakWithExcape isSpaceOrQuote rest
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
simplify (t:ts) = Cmd (unToken t) (args ts) : [StdOut x | x <- outredir ts]
  where
    commons = map (concatMap unToken . filter isNotSpaceToken) . filter nonEmptyGroups . groupBy plainsSeparate

    args = commons . takeWhile isArgsToken

    outredir = commons . drop 1 . dropWhile isArgsToken

    nonEmptyGroups [Space] = False
    nonEmptyGroups _       = True

    isArgsToken StdOutRedir = False
    isArgsToken _           = True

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
builtins = ["cd", "echo", "exit", "pwd", "type"]

action :: Runtime -> [Runtime] -> IO ()
action (Cmd "exit" _) _
  = pure ()
action (Cmd "echo" args) extras
  = outLn extras $ unwords args
action (Cmd "pwd" _) extras
  = getCurrentDirectory >>= outLn extras
action (Cmd "cd" target) _
  | null target     = putStrLn "" -- TODO not yet
  | target == ["~"] = do
      home <- getHomeDirectory
      setCurrentDirectory home
  | otherwise       = do
      let path = unwords target
      exists <- doesDirectoryExist path
      if exists
        then setCurrentDirectory path
        else putStrLn $ "cd: " <> path <> ": No such file or directory"
action (Cmd "type" args) extras
  = let what = unwords args in
    if what `elem` builtins
    then outLn extras $ what <> " is a shell builtin"
    else external args (\cmd -> putStrLn $ cmd <> ": not found") (\p -> outLn extras $ what <> " is " <> p)
action (Cmd exe args) extras
  = external [exe] (\cmd -> putStrLn $ cmd <> ": command not found") (\_ -> void $ runExternal exe args extras)

outLn :: [Runtime] -> String -> IO ()
outLn (find runtimeStdOutRedireciton -> Just (StdOut path)) message = withFile path WriteMode (`hPutStrLn` message)
outLn _                                                     message = putStrLn message

external :: [String] -> (String -> IO ()) -> (FilePath -> IO ()) -> IO ()
external []      _ _ = putStrLn ""
external (cmd:_) f r = do
  exe <- findExecutable cmd
  case exe of
    Nothing -> f cmd
    Just p  -> r p

runExternal :: String -> [String] -> [Runtime] -> IO ExitCode
runExternal cmd args (find runtimeStdOutRedireciton -> Just (StdOut path)) =
  withFile path WriteMode $ \h -> do
    let stdout = UseHandle h
    (_,_,_,p) <- createProcess_ ("runExternal: " <> cmd) (proc cmd args) { std_out = stdout, delegate_ctlc = True }
    waitForProcess p
runExternal cmd args _ = do
  (_,_,_,p) <- createProcess_ ("runExternal: " <> cmd) (proc cmd args) { delegate_ctlc = True }
  waitForProcess p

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
