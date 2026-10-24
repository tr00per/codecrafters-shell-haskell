module Main (main) where

import System.IO (hFlush, stdout)

main :: IO ()
main = do
    putStr "$ "
    hFlush stdout

    cmd <- getLine
    putStrLn $ cmd <> ": command not found"

    main -- silly forever loop
