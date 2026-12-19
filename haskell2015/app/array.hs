{-# LANGUAGE BangPatterns #-}

module Array where

import qualified Data.Array.MArray as M
import qualified Data.Array.Base as A

-- The latest version of array contains this function, but it caused a dependency
--  conflict when installing parsec. We copied the function here and downgraded
--  our array dependency.
modifyArray' :: (M.MArray a e m, M.Ix i) => a i e -> i -> (e -> e) -> m ()
modifyArray' marr i f = do
  (l,u) <- A.getBounds marr
  n <- A.getNumElements marr
  let idx = A.safeIndex (l,u) n i
  x <- A.unsafeRead marr idx
  let !x' = f x
  A.unsafeWrite marr idx x'
