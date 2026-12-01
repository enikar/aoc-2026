-- AoC 2026, day 1


{-# LANGUAGE ImportQualifiedPost #-}

import System.IO (readFile')
import Data.Maybe (fromMaybe)
import Text.Read (readMaybe)
import Data.List (sortOn)
import Data.Ord (Down(..))
import Data.IntMap.Strict qualified as IM


getDatas :: String -> IO [Int]
getDatas filename = parseDatas <$> readFile' filename
  where
    parseDatas s = map readInt (lines s)

    readInt s = fromMaybe errReadInt (readMaybe s)
      where
        errReadInt = error ("getDatas: readInt: not an Int: " <> s)

printSolution :: Show a => String -> a -> IO ()
printSolution part sol = putStrLn (part <> ": " <> show sol)

main :: IO ()
main = do
  datas <- getDatas "day1.txt"
  let assocs = IM.toList (IM.fromListWith (+) (map (,1::Int) datas))
      descending = sortOn (Down . snd) assocs
      ascending = sortOn snd assocs
  printSolution "Part1" (solve descending)
  printSolution "Part2" (solve ascending)

solve :: [(Int,Int)] -> Int
solve = product . take 3 . map fst
