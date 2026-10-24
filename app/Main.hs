module Main (main) where

import Control.Monad (when, void)
import System.Directory (findExecutable, getCurrentDirectory, setCurrentDirectory, doesDirectoryExist, getHomeDirectory)
import System.IO (hFlush, stdout)
import System.Process (proc, CreateProcess(delegate_ctlc), createProcess_, waitForProcess)
import System.Exit (ExitCode)

builtins :: [String]
builtins = ["cd", "echo", "exit", "pwd", "type"]

main :: IO ()
main = do
  putStr "$ "
  hFlush stdout

  userInput <- getLine
  nullGuarded action $ words userInput

  when (userInput /= "exit") main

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
