{-# LANGUAGE NumericUnderscores #-}

module Day20 where

import Control.Monad.ST (ST, runST)
import qualified Data.Array.ST as ST

import qualified Data.List as L
import qualified Data.Map as M

import Array (modifyArray')

-- We only need these
primes :: [Int]
primes = [2,3,5,7,11]

highComposites :: Int -> [(Int, M.Map Int Int)]
highComposites max =
  inner [(1, M.empty)] primes
  where
    inner hcs ps
      | hcs == [] = hcs
      | ps  == [] = hcs
      | otherwise = (inner applied ps) ++ (inner hcs (tail ps))
          where
            applied = filter (\(n, _) -> n < max) $ map (\(n, fs) -> (n * p, M.insertWith (+) p 1 fs)) hcs
            p = (head ps)

sumOfDivisors :: M.Map Int Int -> Int
sumOfDivisors factors =
  product $ map (\(p, e) -> sum $ map (p^) [0..e]) $ M.assocs $ factors

nPresents :: (Int, Int) -> Int
nPresents (_, n) = n

house :: (Int, Int) -> Int
house (n, _) = n

hasPresents :: Int -> (Int, Int) -> Bool
hasPresents n = (\(_, nPresents) -> nPresents >= n)

part1 :: Int -> Int
part1 minPresents =
  head $ map house $ filter (hasPresents minPresents) $ map (\(n, factors) -> (n, 10 * (sumOfDivisors factors))) $ L.sort $ highComposites 1_000_000

part2 :: Int -> Int
part2 minPresents =
  head $ map house $ filter (hasPresents minPresents) $ visitHouses 1_000_000
  where
    for list action = mapM_ action list
    -- generate an array of houses, and let each elf visit 50 houses.
    visitHouses nHouses = runST $ do
      arr <- ST.newArray (0, nHouses) 10 :: ST s (ST.STArray s Int Int)
      for [2..nHouses] (
        \elf -> do
          for (take 50 $ [elf,(2*elf)..nHouses]) (
            \house -> do
              modifyArray' arr house (+ (11 * elf))
            )
        )
      ST.getAssocs arr


day20 :: String -> (String, Int, Int)
day20 input = do
  let nPresents = read input
  ("Day 20: Infinite Elves and Infinite Houses", part1 nPresents, part2 nPresents)
