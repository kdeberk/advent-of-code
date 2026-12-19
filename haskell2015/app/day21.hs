module Day21 where

type Item = (String, Int, Int, Int)

weapons :: [Item]
weapons = [
  ("Dagger", 8, 4, 0),
  ("Shortsword", 10, 5, 0),
  ("Warhammer", 25, 6, 0),
  ("Longsword", 40, 7, 0),
  ("Greataxe", 74, 8, 0)]

armor :: [Item]
armor = [
  ("Unarmored", 0, 0, 0),
  ("Leather", 13, 0, 1),
  ("Chainmail", 31, 0, 2),
  ("Splintmail", 53, 0, 3),
  ("Bandedmail", 75, 0, 4),
  ("Platemail", 102, 0, 5)]

rings :: [Item]
rings = [
  ("no-ring", 0, 0, 0),
  ("Damage +1", 25, 1, 0),
  ("Damage +2", 50, 2, 0),
  ("Damage +3", 100, 3, 0),
  ("Defense +1", 20, 0, 1),
  ("Defence +2", 40, 0, 2),
  ("Defense +3", 80, 0, 3)]

combine :: Item -> Item -> Item
combine (name, cost, dam, def) (name', cost', dam', def') = (name ++ "/" ++ name', cost+cost', dam+dam', def+def')

allCombinations :: [Item]
allCombinations = [foldl1 (combine) [weapon, armor, left, right] | weapon <- weapons, armor <- armor, left <- rings, right <- rings, left /= right]

cost :: Item -> Int
cost (_name, cost, _damage, _defence) = cost

data Turn = Player | Boss
type Fighter = (Int, Int, Int)

fight :: Turn -> Fighter -> Fighter -> Bool
fight Player (pHP, pDam, pDef) (bHP, bDam, bDef)
  | bHP <= 0      = True
  | otherwise    = fight Boss (pHP, pDam, pDef) (bHP - damage, bDam, bDef)
    where
      damage
        | pDam <= bDef = 1
        | otherwise    = pDam - bDef

fight Boss (pHP, pDam, pDef) (bHP, bDam, bDef)
  | pHP <= 0      = False
  | otherwise    = fight Player (pHP - damage, pDam, pDef) (bHP, bDam, bDef)
    where
      damage
        | bDam <= pDef = 1
        | otherwise    = bDam - pDef

allWins :: Fighter -> [Item]
allWins boss =
  filter (\(_, __, pDam, pDef) -> fight Player (100, pDam, pDef) boss) allCombinations

allLosses :: Fighter -> [Item]
allLosses boss =
  filter (\(_, __, pDam, pDef) -> not $ fight Player (100, pDam, pDef) boss) allCombinations

part1 :: Fighter -> Int
part1 boss = minimum $ map cost $ allWins boss

part2 :: Fighter -> Int
part2 boss = maximum $ map cost $ allLosses boss

day21 :: String -> (String, Int, Int)
day21 _ = do
  let boss = (103, 9, 2) -- TODO: load values from file
  ("Day 21: RPG Simulator 20XX", part1 boss, part2 boss)
