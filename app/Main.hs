module Main (main) where

import Control.Monad (when)
import System.IO (hFlush, stdout)

main :: IO ()
main = do
    putStr "$ "
    hFlush stdout

    cmd <- getLine
    case cmd of
        "exit" -> pure ()
        _      -> putStrLn $ cmd <> ": command not found"

    when (cmd /= "exit") main
