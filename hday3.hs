-- AoC 2026, day 3

-- Use the Justin Lee's (alias mstksg on github) grid representation.

{-# LANGUAGE ImportQualifiedPost #-}

import System.IO (readFile')
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IM
import Data.IntSet (IntSet)
import Data.IntSet qualified as IS
import Control.Monad (guard)

type Board = IntMap IntSet

printSolution :: Show a => String -> a -> IO ()
printSolution part sol = putStrLn (part <> ": " <> show sol)


-- Build a sparse representation with only '#' coordinates.
-- Use streaming for parsing is a smart idea.
-- The IntMap map line number (y coordinate) to Set of column number (x
-- coordinate).
getDatas :: String -> IO Board
getDatas filename = parseDatas <$> readFile' filename
  where
    parseDatas = IM.fromAscList
      . filter (not . IS.null . snd) -- removes lines without '#'
      . zip [0..] -- creates pair (line number, IntSet of column)
      . map (IS.fromList -- creates an IntSet
              . map fst  -- keep only the colum numbers
              . filter ((=='#') . snd) -- keep only pair with '#' character
              . zip [0..]) -- creates a pair (colum number, Char)
      . lines -- splits the string into lines

    -- another way to write parseDatas with Data.Function.(&)
    -- parseDatas str =
    --   lines str
    --   & map (\line -> zip [0..] line
    --                   & filter ((=='#') . snd)
    --                   & map fst
    --                   & IS.fromList)
    --   & filter (not . IS.null)
    --   & zip [0..]
    --   & IM.fromList


main :: IO ()
main = do
  board <- getDatas "day3.txt"
  let n = part1' board
  printSolution "Part1" n
  printSolution "Part2" (n + part2 board)

-- part1: using many foldl'. It's a bit convoluted.
part1 :: Board -> Int
part1 board = length (IM.foldlWithKey' f [] board)
  where
    --f :: [Square] -> Int -> IntSet -> [Square]
    -- squares is not a list of square, it is a list of () because we
    -- just need the length of the list.
    f squares y0 xs = IS.foldl' g squares xs
      where
        g sqs x0 = IS.foldl' h sqs (IS.filter (>x0) xs)
          where
            h sqs' x
              | checkSquare = () : sqs'
              | otherwise   = sqs'
              where
                --sq = ((x0,y0),(x0, y),(x,y0), (x,y))
                y = y0  + x - x0
                checkSquare = inBoard (V x0 y) board  && inBoard (V x y) board


inBoard :: V Int -> Board -> Bool
inBoard (V x y) board = maybe False (IS.member x) (IM.lookup y board)

-- part1 again, using list monad
part1' :: Board -> Int
part1' board =
  length $ do -- build a list of ()
    (y0, sxs) <- IM.toAscList board
    let xs = IS.toAscList sxs
    x0 <-  xs
    x <- filter (>x0) xs
    let y = y0 + x - x0
    guard (inBoard (V x0 y) board && inBoard (V x y) board)

-- part2 is not efficient.
-- We don't count squares compute by part1.
-- The calculation of points is convoluted.
part2 :: Board -> Int
part2 board =
  length $ do
    let yxss = IM.toAscList board
    (y0, xs) <- yxss
    x0 <- IS.toAscList xs
    (y, xs') <- filter ((>y0) . fst) yxss
    x <-  IS.toAscList (snd (IS.split x0 xs'))
    let p = V x0 y0
        p' = V x y
        v = perp (p' - p)
    guard (inBoard (p+v) board && inBoard (p'+v) board)


-- V represents vector or point in a plane.
-- It simplifies part2
data V a = V a a deriving (Show, Eq, Ord)

instance Functor V where
  fmap f (V x y) = V (f x) (f y)
instance Applicative V where
  pure x = V x x
  V f g  <*> V x y = V (f x) (g y)

instance Num a => Num (V a) where
  (+) = liftA2 (+)
  (-) = liftA2 (-)
  fromInteger  = pure . fromInteger
  (*) = liftA2 (*)
  abs = fmap abs
  signum = fmap signum
  negate = fmap negate

-- compute a perpendicular vector
perp :: Num a => V a -> V a
perp (V x y) = V (negate y) x

-- scalarProd :: Num a => V a -> V a -> a
-- scalarProd (V x y) (V x' y') = x*x' + y*y'

-- complexProd :: Num a => V a -> V a -> V a
-- complexProd (V x y) (V x' y') = V (x*x' - y*y') (xy'+ x'y)

-- linearProd :: Num a => a -> V a -> V a
-- linearProd n (V x y) = V (n*x) (n*y)

-- det :: Num a => V a -> V a -> a
-- det (V x y) (V x' y') = x*y' - x'*y
