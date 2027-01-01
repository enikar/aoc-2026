-- AoC 2026, day 3

-- Use the Justin Lee's (alias mstksg on github) grid representation.
-- and his method to solve the problem using the monad list.

{-# LANGUAGE ImportQualifiedPost #-}

import System.IO (readFile')
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IM
import Data.IntSet (IntSet)
import Data.IntSet qualified as IS

-- next is for using list monad.
import Control.Monad (guard)

-- The use of V2 simplifies part2
import Linear.V2 (V2(..), perp)

type Board = IntMap IntSet

printSolution :: Show a => String -> a -> IO ()
printSolution part sol = putStrLn (part <> ": " <> show sol)


-- Build a sparse representation with only '#' coordinates.
-- Use streaming for parsing is a smart idea.
-- The IntMap map line number (y coordinate) to IntSet of column number (x
-- coordinate).
readBoard :: String -> IO Board
readBoard filename = parseDatas <$> readFile' filename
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
    --   & zip [0..]
    --   & filter (not . IS.null)
    --   & IM.fromAscList

    -- yet another way to write parseDatas, using comprenhension list.
    -- parseDatas str = IM.fromAscList
    --   [(y, sx)
    --   |(y,line) <- zip [0..] (lines str)
    --   ,let sx = IS.fromList
    --          [x
    --          |(x, c) <- zip [0..] line
    --          ,c == '#'
    --          ]
    --   ,not (IS.null sx)
    --   ]

    -- and finally another example using foldl'
    -- parseDatas :: String -> Board
    -- parseDatas str = foldl' f IM.empty (zip [0..] (lines str))
    --   where
    --     f acc (y, line)
    --       | IS.null sline = acc
    --       | otherwise     = IM.insert y sline acc
    --       where
    --         sline = foldl' g IS.empty (zip [0..] line)
    --         g set (x, c)
    --           | c == '#'  = IS.insert x set
    --           | otherwise = set

main :: IO ()
main = do
  board <- readBoard "day3.txt"
  let n = part1c board
  printSolution "Part1" n
  printSolution "Part2" (n + part2 board)


-- is the point (V2 x y) in the board?
inBoard :: V2 Int -> Board -> Bool
inBoard (V2 x y) board = maybe False (IS.member x) (IM.lookup y board)

-- part1 counts squares which sides are in a line or in a column.
-- Using many foldl'. It's a bit convoluted.
-- part1a :: Board -> Int
-- part1a board = length (IM.foldlWithKey' f [] board)
--   where
--     -- squares is not a list of square, it is a list of () because we
--     -- just need the length of the list.
--     f :: [()] -> Int -> IntSet -> [()]
--     f squares y0 xs = IS.foldl' g squares xs
--       where
--         g sqs x0 = IS.foldl' h sqs (IS.filter (>x0) xs)
--           where
--             h sqs' x
--               | checkSquare = () : sqs'
--               | otherwise   = sqs'
--               where
--                 --sq = ((x0,y0),(x0, y),(x,y0), (x,y))
--                 y = y0  + x - x0
--                 checkSquare = inBoard (V2 x0 y) board
--                               && inBoard (V2 x y) board

-- Using foldl' again but just count, doesn't produce a list.
-- part1b :: Board -> Int
-- part1b board = IM.foldlWithKey' f 0 board
--   where
--     f cnt0 y0 xs = IS.foldl' g cnt0 xs
--       where
--         g cnt1 x0 = IS.foldl' h cnt1 (snd (IS.split x0 xs))
--           where
--             h cnt2 x
--               | checkSquare = cnt2 + 1
--               | otherwise   = cnt2
--                 where
--                   y = y0 + x - x0
--                   checkSquare = inBoard (V2 x0 y) board
--                                 && inBoard (V2 x y) board

-- part1 again, using list monad: the better way.
part1c :: Board -> Int
part1c board =
  length $ do -- build a list of ()
    (y0, sxs) <- IM.toAscList board
    let xs = IS.toAscList sxs
    x0 <-  xs
    x <- filter (>x0) xs
    let y = y0 + x - x0
    guard (inBoard (V2 x0 y) board && inBoard (V2 x y) board)

-- part2 counts squares which sides are not in a line or a column.
-- it's not very fast, we need to try each pair of points and construct
-- two points such as the four points shape a square.
part2 :: Board -> Int
part2 board =
  length $ do
    let yxss = IM.toAscList board
    (y0, xs) <- yxss
    x0 <- IS.toAscList xs
    let p = V2 x0 y0
    (y, xs') <- filter ((>y0) . fst) yxss
    x <-  IS.toAscList (snd (IS.split x0 xs'))
    let p' = V2 x y
        v = perp (p' - p)
    guard (inBoard (p+v) board && inBoard (p'+v) board)
