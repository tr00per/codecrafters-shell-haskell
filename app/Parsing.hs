{-# LANGUAGE TupleSections #-}
module Parsing
( parseInput
) where

import Control.Arrow (first)
import Control.Exception (bracket, try, IOException)
import Control.Monad (when, void, forM_, forM)
import Data.Char (isSpace)
import Data.Function (on)
import Data.List (groupBy, unfoldr, stripPrefix, find, maximumBy)
import Data.Maybe (catMaybes, isJust)
-- import Debug.Trace (traceShowId)
import System.Directory (findExecutable, getCurrentDirectory, setCurrentDirectory, doesDirectoryExist, getHomeDirectory)
import System.Exit (ExitCode(..))
import System.IO (IOMode(WriteMode, AppendMode), hFlush, stdout, withFile, hPutStrLn, Handle)
import System.Process (proc, CreateProcess(delegate_ctlc, std_out, std_err), createProcess_, waitForProcess, StdStream (Inherit, UseHandle), getPid, ProcessHandle, Pid, getProcessExitCode)

import Types
import Utils (replace)

debug :: Show a => a -> a
-- debug = traceShowId
debug = id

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

    skipWS = dropWhile isSpace

    iter :: String -> Maybe (Token, String)
    iter ""                 = Nothing
    iter ('\'':rest)        = inner' rest
    iter ('"':rest)         = inner'' rest
    iter ('\\':next:rest)   = prepend next $ iter rest
    iter ('>':'>':rest)     = Just (StdOutRedir RedirectAndAppend, skipWS rest)
    iter ('1':'>':'>':rest) = Just (StdOutRedir RedirectAndAppend, skipWS rest)
    iter ('2':'>':'>':rest) = Just (StdErrRedir RedirectAndAppend, skipWS rest)
    iter ('>':rest)         = Just (StdOutRedir RedirectAndOverwrite, skipWS rest)
    iter ('1':'>':rest)     = Just (StdOutRedir RedirectAndOverwrite, skipWS rest)
    iter ('2':'>':rest)     = Just (StdErrRedir RedirectAndOverwrite, skipWS rest)
    iter ('&':rest)         = Just (SendToBg, skipWS rest)
    iter (' ':rest)         = Just (Space, skipWS rest)
    iter (c:rest)           = let (word, andThen) = breakWithExcape isSpaceOrQuote rest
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
simplify (t:ts) = Cmd shouldSendToBg (unToken t) (args ts) : [StdOut m p | (m, p) <- redir isStdOutRedir ts] ++  [StdErr m p | (m, p) <- redir isStdErrRedir ts]
  where
    commons = map (concatMap unToken . filter isNotSpaceToken) . filter nonEmptyGroups . groupBy plainsSeparate

    args = commons . takeWhile isArgsToken

    redir needle = modeAndPath . dropWhile (not . needle)
      where
        modeAndPath []     = []
        modeAndPath (a:as) = fmap (tMode a,) . commons . takeWhile isArgsToken $ as

    shouldSendToBg = any isSendToBg ts

    nonEmptyGroups [Space] = False
    nonEmptyGroups _       = True

    isArgsToken StdOutRedir{} = False
    isArgsToken StdErrRedir{} = False
    isArgsToken SendToBg      = False
    isArgsToken _             = True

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
prepend c (Just (word, rest)) = Just ((c:) `over` word, rest)
