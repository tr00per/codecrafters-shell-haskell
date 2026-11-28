{-# OPTIONS -Wall -Werror #-}
module Main
( main
) where

import Control.Monad (when, void)
import System.IO (hFlush, stdout)

import Execution (action, ensureRedirectTargetsExist, listJobs, reapJobs)
import Parsing (parseInput)
import Readline (readline)
import Types (App(runApp), Environment(lastCode), modify, newEnvironment, lift)
import Utils (nullGuarded)

main :: IO ()
main = void $ runApp loop newEnvironment

loop :: App ()
loop = do
  listJobs False []
  reapJobs

  lift $ putStr "$ "
  lift $ hFlush stdout

  userInput <- lift readline
  ec <- nullGuarded (ensureRedirectTargetsExist action) $ parseInput userInput
  modify $ \env -> env { lastCode = ec }

  when (userInput /= "exit") loop
