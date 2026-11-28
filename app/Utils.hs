{-# OPTIONS -Wall -Werror #-}
module Utils where

import Data.List (stripPrefix)
import System.Exit (ExitCode(..))

--------------------------------------------------------------------------------
-- Utils
--------------------------------------------------------------------------------

nullGuarded :: Applicative m => (a -> [a] -> m ExitCode) -> [a] -> m ExitCode
nullGuarded _ []     = pure ExitSuccess
nullGuarded a (x:xs) = a x xs

-- | From the "extra" package, Data.List.Extra
replace :: Eq a => [a] -> [a] -> [a] -> [a]
replace [] to xxs = go xxs
  where go [] = to
        go (x:xs) = to ++ x : go xs
replace from to xxs | Just xs <- stripPrefix from xxs = to ++ replace from to xs
replace from to (x:xs) = x : replace from to xs
replace _from _to [] = []
