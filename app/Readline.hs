{-# OPTIONS -Wall -Werror #-}
module Readline
( readline

, main
) where

import Control.Exception
import Control.Monad
-- import Debug.Trace (traceShowId)
import System.IO
import System.IO.Error

debug :: Show a => a -> a
-- debug = traceShowId
debug = id

--------------------------------------------------------------------------------
-- More or less smart input with completions, because I can't add 'readline' to deps
--------------------------------------------------------------------------------

data KeyInput
  = KeyChar Char
  | KeyTab
  | KeyNewLine
  | KeyEOF
  deriving (Eq, Show)

isCharKey :: KeyInput -> Bool
isCharKey KeyChar{} = True
isCharKey _         = False

getCharFromKey :: KeyInput -> Char
getCharFromKey (KeyChar ch) = ch
getCharFromKey KeyTab       = '\t'
getCharFromKey KeyNewLine   = '\n'
getCharFromKey KeyEOF       = '\EOT'

unwrap :: [KeyInput] -> String
unwrap = map getCharFromKey . filter isCharKey

readline :: IO String
readline = do
  inBuff <- hGetBuffering stdin
  hSetBuffering stdin NoBuffering
  outBuff <- hGetBuffering stdout
  hSetBuffering stdout NoBuffering
  oldEcho <- hGetEcho stdin
  hSetEcho stdin False

  basic <- unfoldWhileM (breakOnNewLineOrTab . debug) $ catchJust (guard . isEOFError) readkey (const (pure KeyEOF))
  -- print basic

  hSetEcho stdin oldEcho
  hSetBuffering stdin inBuff
  hSetBuffering stdout outBuff

  pure $ unwrap basic

readkey :: IO KeyInput
readkey = do
  ch <- hGetChar stdin
  case ch of
    '\r'   -> pure KeyNewLine
    '\n'   -> pure KeyNewLine
    '\t'   -> pure KeyTab <- run completions here
    '\NUL' -> pure KeyEOF
    '\EOT' -> pure KeyEOF
    char   -> hPutChar stdout char >> hFlush stdout >> pure (KeyChar char)

-- breakOnNewLine :: Char -> Bool
-- breakOnNewLine = (/= '\n')

breakOnNewLineOrTab :: KeyInput -> Bool
breakOnNewLineOrTab = (`notElem` [KeyNewLine, KeyEOF])

-- | Stolen from monad-loops
unfoldWhileM :: Monad m => (a -> Bool) -> m a -> m [a]
unfoldWhileM p m = loop id
    where
        loop f = do
            x <- m
            if p x
                then loop (f . (x:))
                else return (f [])

main :: IO ()
main = do
  putStr "> "
  hFlush stdout
  readline >>= putStrLn
