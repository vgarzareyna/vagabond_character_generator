module Main where

import Die
import Control.Monad.IO.Class
import Ancestry
import PlayerClass

-- 11-26 Human 
-- 31-36 Dwarf 
-- 41-46 Elf 
-- 51-53 Halfling
-- 54-56 Draken
-- 61-63 Goblin
-- 64-66 Orc


rollD66 :: (Monad m, MonadIO m) => DieMod -> m (Result 0 (Int, Int))
rollD66 mode = do 
  (MkResult r1) <- rollDie @6 MkD6 mode
  (MkResult r2) <- rollDie @6 MkD6 mode
  pure $ MkResult (r1, r2)


data D66R = MkD66R Int Int
  deriving (Eq, Ord)

instance Show D66R where 
  show (MkD66R a b) = shows a . shows b $ ""

toAncestry :: D66R -> Ancestry
toAncestry res
 | res <= MkD66R 2 6 = Human
 | res <= MkD66R 3 6 = Dwarf
 | res <= MkD66R 4 6 = Elf
 | res <= MkD66R 5 3 = Halfling
 | res <= MkD66R 5 6 = Draken
 | res <= MkD66R 6 3 = Goblin
 | otherwise         = Orc


toPlayerClass :: D66R -> PlayerClass 
toPlayerClass res
 | res <= MkD66R 1 2 = Alchemist
 | res <= MkD66R 1 4 = Barbarian
 | res <= MkD66R 1 6 = Bard
 | res <= MkD66R 2 2 = Dancer
 | res <= MkD66R 2 4 = Druid
 | res <= MkD66R 2 6 = Fighter
 | res <= MkD66R 3 2 = Gunslinger
 | res <= MkD66R 3 4 = Hunter
 | res <= MkD66R 3 6 = Luminary
 | res <= MkD66R 4 2 = Magus
 | res <= MkD66R 4 4 = Merchant
 | res <= MkD66R 4 6 = Pugilist
 | res <= MkD66R 5 2 = Revelator
 | res <= MkD66R 5 4 = Rogue
 | res <= MkD66R 5 6 = Sorcerer
 | res <= MkD66R 6 2 = Vanguard
 | res <= MkD66R 6 4 = Witch
 | otherwise         = Wizard

-- TODO: Result could use Type-Level Naturals
-- TODO: Array could be fixed-length/n-ple
toStatBlock :: Result 8 Int -> [Int]
toStatBlock (MkResult 1) = [5, 5, 5, 5, 3, 3]
toStatBlock (MkResult 2) = [6, 5, 5, 4, 3, 3]
toStatBlock (MkResult 3) = [6, 6, 4, 4, 3, 3]
toStatBlock (MkResult 4) = [6, 6, 5, 3, 3, 2]
toStatBlock (MkResult 5) = [7, 5, 4, 4, 3, 3]
toStatBlock (MkResult 6) = [7, 5, 5, 3, 3, 2]
toStatBlock (MkResult 7) = [7, 6, 4, 3, 3, 2]
toStatBlock (MkResult _) = [7, 7, 3, 3, 2, 2]


main :: IO ()
main = do
  putStrLn "Hello"
