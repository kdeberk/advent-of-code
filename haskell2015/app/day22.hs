{-# LANGUAGE TemplateHaskell #-}

module Day22 where

import Data.Maybe (fromJust)
import Control.Lens
import Control.Lens.TH

data Player = Player { playerHp :: Int, mana :: Int, armor :: Int }
  deriving (Read, Show, Eq)
data Boss = Boss { bossHp :: Int, damage :: Int }
  deriving (Read, Show, Eq)
type ActiveEffect = (Player, Boss) -> (Player, Boss)
data State = State ( turn :: Int, player :: Player, boss :: Boss, effects :: [ActiveEffect])

makeLenses ''Player
makeLenses ''Boss

-- type Boss = (Int, Int)


-- type Spell = State -> Maybe State

magicMissile :: State -> Maybe State
magicMissile (n, player, boss, effects)
  | mana < 53 = Nothing
  | otherwise = Just (n, (playerHp, mana - 53, armor), (bossHp - 4, dmg), effects)
  where
    (playerHp, mana, armor) = player
    (bossHp, dmg) = boss

-- drain :: State -> Maybe State
-- drain (n, player, boss, effects)
--   | mana < 73 = Nothing
--   | otherwise = Just (n, (playerHp + 2, mana - 73, armor), (bossHp - 2, dmg), effects)
--   where
--     (playerHp, mana, armor) = player
--     (bossHp, dmg) = boss

-- shield :: State -> Maybe State
-- shield (n, player, boss, effects)
--   | mana < 113 = Nothing
--   | otherwise = Just (n, (playerHp , mana - 113, armor + 6), boss, effects ++ [shieldEffect 6])
--   where
--     (playerHp, mana, armor) = player
--     (bossHp, dmg) = boss

-- shieldEffect :: Int -> (Int, Player, Boss) -> Maybe (Player, Boss)
-- shieldEffect n =
--   (\(n', (hp, mana, armor), boss) ->
--       if n < n' then
--         Nothing
--       else if
--         Just (


-- bossTurn :: State -> Maybe State
-- bossTurn (n, player, boss, effects)
--   | playerHp <= dmg = Nothing
--   | otherwise = Just (n, (playerHp - dmg, mana, armor), boss, effects)
--     where
--       (playerHp, mana, armor) = player
--       (_, dmg) = boss

-- initial :: State
-- initial = (0, (50, 500, 0), (58, 9), [])


-- spells :: [Spell]
-- spells = [
--   ("Magic Missile", 53, 4, 0, 0, 0),
--   ("Drain", 73, 2, 2, 0, 0),
--   ("Shield", 113, 0, 6, 0, 7),
--   ("Poison", 173, 3, 6, 0, 0),
--   ("Recharge", 229,


-- weapons :: [Item]
-- weapons = [
--   ("Dagger", 8, 4, 0),
--   ("Shortsword", 10, 5, 0),
--   ("Warhammer", 25, 6, 0),
--   ("Longsword", 40, 7, 0),
--   ("Greataxe", 74, 8, 0)]

-- armor :: [Item]
-- armor = [
--   ("Unarmored", 0, 0, 0),
--   ("Leather", 13, 0, 1),
--   ("Chainmail", 31, 0, 2),
--   ("Splintmail", 53, 0, 3),
--   ("Bandedmail", 75, 0, 4),
--   ("Platemail", 102, 0, 5)]

-- rings :: [Item]
-- rings = [
--   ("no-ring", 0, 0, 0),
--   ("Damage +1", 25, 1, 0),
--   ("Damage +2", 50, 2, 0),
--   ("Damage +3", 100, 3, 0),
--   ("Defense +1", 20, 0, 1),
--   ("Defence +2", 40, 0, 2),
--   ("Defense +3", 80, 0, 3)]

-- combine :: Item -> Item -> Item
-- combine (name, cost, dam, def) (name', cost', dam', def') = (name ++ "/" ++ name', cost+cost', dam+dam', def+def')

-- allCombinations :: [Item]
-- allCombinations = [foldl1 (combine) [weapon, armor, left, right] | weapon <- weapons, armor <- armor, left <- rings, right <- rings, left /= right]

-- cost :: Item -> Int
-- cost (_name, cost, _damage, _defence) = cost

-- data Turn = Player | Boss

-- fight :: Turn -> Fighter -> Fighter -> Bool
-- fight Player (pHP, pDam, pDef) (bHP, bDam, bDef)
--   | bHP <= 0      = True
--   | otherwise    = fight Boss (pHP, pDam, pDef) (bHP - damage, bDam, bDef)
--     where
--       damage
--         | pDam <= bDef = 1
--         | otherwise    = pDam - bDef

-- fight Boss (pHP, pDam, pDef) (bHP, bDam, bDef)
--   | pHP <= 0      = False
--   | otherwise    = fight Player (pHP - damage, pDam, pDef) (bHP, bDam, bDef)
--     where
--       damage
--         | bDam <= pDef = 1
--         | otherwise    = bDam - pDef

-- allWins :: Boss -> [Item]
-- allWins boss =
--   filter (\(_, __, pDam, pDef) -> fight Player (100, pDam, pDef) boss) allCombinations

-- -- allLosses :: Boss -> [Item]
-- -- allLosses boss =
-- --   filter (\(_, __, pDam, pDef) -> not $ fight Player (100, pDam, pDef) boss) allCombinations

part1 :: Boss -> Int
part1 boss = 0 -- minimum $ map cost $ allWins boss

part2 :: Boss -> Int
part2 boss = 0

day22 :: String -> (String, Int, Int)
day22 _ = do
  let boss = (58, 9) -- TODO: load values from file
  ("Day 22: Wizard Simulator 20XX", part1 boss, part2 boss)
