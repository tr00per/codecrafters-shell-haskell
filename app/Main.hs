module Main (main) where

import Control.Monad (when, void)
import Data.Char (isSpace)
import Data.List (unfoldr, stripPrefix)
import System.Directory (findExecutable, getCurrentDirectory, setCurrentDirectory, doesDirectoryExist, getHomeDirectory)
import System.Exit (ExitCode)
import System.IO (hFlush, stdout)
import System.Process (proc, CreateProcess(delegate_ctlc), createProcess_, waitForProcess)

builtins :: [String]
builtins = ["cd", "echo", "exit", "pwd", "type"]

main :: IO ()
main = do
  putStr "$ "
  hFlush stdout

  userInput <- getLine
  nullGuarded action $ splitInput userInput

  when (userInput /= "exit") main

-- | Messy input parsing, but suprisingly works so far
splitInput :: String -> [String]
splitInput = unfoldr iter . removeDoubles
  where
    removeDoubles :: String -> String
    removeDoubles = replace "\'\'" "" . replace "\"\"" ""

    iter :: String -> Maybe (String, String)
    iter ""          = Nothing
    iter ('\'':rest) = inner' rest
    iter ('"':rest)  = inner'' rest
    iter (' ':rest)  = iter $ dropWhile isSpace rest
    iter (c:rest)    = let (word, andThen) = break isSpace rest
                       in Just (c:word, andThen)

    inner' :: String -> Maybe (String, String)
    inner' ""          = Nothing -- TODO mismatched quotes handling
    inner' ('\'':rest) = iter rest
    inner' (c:rest)    = let (word, _:andThen) = break isSingleQuote rest
                        in Just (c:word, andThen)

    isSingleQuote :: Char -> Bool
    isSingleQuote '\'' = True
    isSingleQuote _    = False

    inner'' :: String -> Maybe (String, String)
    inner'' ""         = Nothing -- TODO mismatched quotes handling
    inner'' ('"':rest) = iter rest
    inner'' (c:rest)   = let (word, _:andThen) = break isDoubleQuote rest
                         in Just (c:word, andThen)

    isDoubleQuote :: Char -> Bool
    isDoubleQuote '"' = True
    isDoubleQuote _   = False

nullGuarded :: (String -> [String] -> IO ()) -> [String] -> IO ()
nullGuarded _ []     = pure ()
nullGuarded a (x:xs) = a x xs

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

-- | From the "extra" package, Data.List.Extra
replace :: Eq a => [a] -> [a] -> [a] -> [a]
replace [] to xs = go xs
    where go [] = to
          go (x:xs) = to ++ x : go xs
replace from to xs | Just xs <- stripPrefix from xs = to ++ replace from to xs
replace from to (x:xs) = x : replace from to xs
replace from to [] = []
