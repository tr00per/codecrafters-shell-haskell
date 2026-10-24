module Main (main) where

import Control.Monad (unless, when)
import System.Directory (findExecutable)
import System.IO (hFlush, stdout)

builtins :: [String]
builtins = ["echo", "exit", "type"]

main :: IO ()
main = do
  putStr "$ "
  hFlush stdout

  userInput <- getLine
  let cmd = words userInput
  unless (null cmd) $ do
    action (head cmd) (drop 1 cmd)

  when (userInput /= "exit") main

action :: String -> [String] -> IO ()
action "exit" _
  = pure ()
action "echo" args
  = putStrLn $ unwords args
action "type" args
  = let what = unwords args in
    if what `elem` builtins
    then putStrLn $ what <> " is a shell builtin"
    else do
      exe <- findExecutable what
      case exe of
        Nothing -> putStrLn $ what <> ": not found"
        Just p  -> putStrLn $ what <> " is " <> p
action cmd _
  = putStrLn $ cmd <> ": command not found"
