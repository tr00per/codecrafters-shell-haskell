module Main (main) where

import Control.Monad (when, void)
import Data.Char (isSpace)
import Data.List (groupBy, unfoldr, stripPrefix)
-- import Debug.Trace (traceShowId)
import System.Directory (findExecutable, getCurrentDirectory, setCurrentDirectory, doesDirectoryExist, getHomeDirectory)
import System.Exit (ExitCode)
import System.IO (hFlush, stdout)
import System.Process (proc, CreateProcess(delegate_ctlc), createProcess_, waitForProcess)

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

data Token
  = Space
  | Plain String
  | SingleQuoted String
  | DoubleQuoted String
  deriving (Show)

isNotSpaceToken :: Token -> Bool
isNotSpaceToken Space = False
isNotSpaceToken _     = True

unToken :: Token -> String
unToken Space            = "[space]" -- these should be removed during processing
unToken (Plain x)        = x
unToken (SingleQuoted x) = x
unToken (DoubleQuoted x) = x

on :: (String -> String) -> Token -> Token
on f (Plain x)        = Plain $ f x
on f (SingleQuoted x) = SingleQuoted $ f x
on f (DoubleQuoted x) = DoubleQuoted $ f x

--------------------------------------------------------------------------------
-- Parsing
--------------------------------------------------------------------------------

-- | Messy input parsing, but suprisingly it works so far
--   Parsec is not available in this exercise :P
parseInput :: String -> [String]
parseInput = debug . simplify . debug . unfoldr (debug . iter) . removeDoubles
  where
    removeDoubles :: String -> String
    removeDoubles = replace "\'\'" "" . replace "\"\"" ""

    iter :: String -> Maybe (Token, String)
    iter ""               = Nothing
    iter ('\'':rest)      = inner' rest
    iter ('"':rest)       = inner'' rest
    iter (' ':rest)       = Just (Space, dropWhile isSpace rest)
    iter ('\\':next:rest) = prepend next $ iter rest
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

simplify :: [Token] -> [String]
simplify []     = []
simplify (t:ts) = unToken t : args ts
  where
    args = map (concat . map unToken . filter isNotSpaceToken) . groupBy plainsSeparate

    plainsSeparate _       Space{}        = False
    plainsSeparate Plain{} Plain{}        = False
    plainsSeparate SingleQuoted{} Plain{} = False
    plainsSeparate DoubleQuoted{} Plain{} = False
    plainsSeparate _             _        = True

breakWithExcape :: (Char -> Bool) -> String -> (String, String)
breakWithExcape _ xs@[] = (xs, xs)
breakWithExcape p xxs@(x:xs)
  | x == '\\' = let (next,rest) = (take 1 xs, drop 1 xs)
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

action :: String -> [String] -> IO ()
action "exit" _
  = pure ()
action "echo" args
  = putStrLn $ unwords args
action "pwd" _
  = getCurrentDirectory >>= putStrLn
action "cd" target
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
action "type" args
  = let what = unwords args in
    if what `elem` builtins
    then putStrLn $ what <> " is a shell builtin"
    else external args (\cmd -> putStrLn $ cmd <> ": not found") (\p -> putStrLn $ what <> " is " <> p)
action cmd args
  = external [cmd] (\cmd -> putStrLn $ cmd <> ": command not found") (\_ -> void $ runExternal cmd args)

external :: [String] -> (String -> IO ()) -> (FilePath -> IO ()) -> IO ()
external []         _ _ = putStrLn ""
external (cmd:args) f r = do
  exe <- findExecutable cmd
  case exe of
    Nothing -> f cmd
    Just p  -> r p

runExternal :: String -> [String] -> IO ExitCode
runExternal cmd args = do
  (_,_,_,p) <- createProcess_ "rawSystem" (proc cmd args) { delegate_ctlc = True }
  waitForProcess p

--------------------------------------------------------------------------------
-- Utils
--------------------------------------------------------------------------------

nullGuarded :: (String -> [String] -> IO ()) -> [String] -> IO ()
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
