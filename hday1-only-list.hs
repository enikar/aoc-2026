-- AoC 2026, day 1
-- This version use only list.
-- It's slower than the first version, but it was fun to write it.

import System.IO (readFile')
import Data.Maybe (fromMaybe)
import Text.Read (readMaybe)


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
  assocs <- buildAssocs <$> getDatas "day1.txt"
  let (bottom, top) = solve assocs
  printSolution "Part1" top
  printSolution "Part2" bottom

solve :: [(Int,Int)] -> (Int, Int)
solve assocs = (product (keys bottom), product (keys top))
  where
   keys = map fst
   start = sort (take 3 assocs)
   sort = foldl' insert []

   (bottom, top) = foldl' g (start,start) (drop 3 assocs)
     where
       g (bots, tops) (n, f)
         | f < b = (insert (init bots) (n,f), tops)
         | f > t = (bots, insert (drop 1 tops) (n,f))
         | otherwise = (bots, tops)
           where
             (_,t) = tops !! 0
             (_,b) = last bots

insert :: Ord b => [(a,b)] -> (a,b) -> [(a,b)]
insert [] n = [n]
insert ((x,f):xs) (n,f')
  | f' < f    = (n,f') : (x,f) : xs
  | otherwise = (x ,f) : insert xs (n,f')

buildAssocs :: (Eq a, Integral b) => [a] -> [(a,b)]
buildAssocs = foldl' g []
  where
    g [] e = [(e,1)]
    g ((x,f):xs) e
      | e == x    = (x,f+1) : xs
      | otherwise = (x,f) : g xs e
