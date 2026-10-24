module Main (main) where

import Control.Monad (when)
import System.IO (hFlush, stdout)

main :: IO ()
main = do
    putStr "$ "
    hFlush stdout

    userInput <- getLine
    let cmd = words userInput
    case cmd of
        "exit":_    -> pure ()
        "echo":rest -> putStrLn $ unwords rest
        _           -> putStrLn $ userInput <> ": command not found"

    when (userInput /= "exit") main
