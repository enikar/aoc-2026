-- AoC 2026, day 2

{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LambdaCase #-}

import System.IO (readFile')
import Data.List (elemIndex)
import Data.Maybe (fromMaybe)
import Control.Monad.Extra (loop)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Sequence qualified as Seq
import Data.Sequence
 ((|>)
 ,ViewR(..)
 ,viewr
 )
motif :: String
motif = "roygbv"

printSolution :: Show a => String -> a -> IO ()
printSolution part sol = putStrLn (part <> ": " <> show sol)

getDatas :: String -> IO String
getDatas filename = parseDatas <$> readFile' filename
  where
    -- This is to ensure there is no LF at the end of the string,
    -- though, it is a bit ugly
    parseDatas = (!! 0) . lines

main :: IO ()
main = do
  program <- getDatas "day2.txt"
  printSolution "Part1" (part1 program)
  printSolution "Part2" (part2d program)


part1 :: String -> Int
part1 program = fst (foldl' g (0, cycle motif) program)
  where
    lg = length motif

    g :: (Int, String) -> Char -> (Int, String)
    g (d, pat) instr =
         case elemIndex instr (take lg pat) of
              Just 0  -> (d+lg, pat)
              Just n -> (d+n, drop n pat)
              -- The next case shouldn't happen except if a bad
              -- instruction is in the program.
              Nothing -> error ("part1: no such instruction: " <> show instr)

-- This a bit convoluted. I think I should simplify.
-- One way is to set index when searching the next instruction.
-- To accomplish this, we can use (zip [6,5..1] (x : reverse xs))
-- in the search function. Then we don't need Sequence and elemIndex
part2a :: String -> Int
part2a program = loop next (0, cycle motif, buildProg program)
  where
    lg = length motif

    next :: (Int, [Char], Map Char Int) -> Either (Int, [Char], Map Char Int) Int
    next (d, pat, prog)
      | M.null prog  = Right d
      | otherwise = case elemIndex instr pat' of
          Nothing -> error ("part2: no such instruction: " <> show instr)
          Just 0  -> Left (d+lg, pat, prog')
          Just n  -> Left (d+n, drop n pat, prog')
      where
        pat' = take lg pat
        instr = case pat' of
          []     -> error "part2: pattern is empty."
          (x:xs) -> search (viewr (Seq.fromList xs |> x))

        search EmptyR = error "part2: search instruction not found."
        search (xs :> x)
          | M.member x prog  = x
          | otherwise        = search (viewr xs)

        prog' = reduceProg instr prog

-- That works. Now We can build a stream rather than using the loop function
-- to be more haskellish
part2b :: String -> Int
part2b program = loop next (0, cycle motif, buildProg program)
  where
    lg = length motif

    next :: (Int, [Char], Map Char Int) -> Either (Int, [Char], Map Char Int) Int
    next (d, pat, prog)
      | M.null prog  = Right d
      | otherwise = Left (d+n, drop n pat, prog')
      where
        (n, instr) = nextInstruction lg prog (take lg pat)
        prog' = reduceProg instr prog

-- In Haskell, streaming is better than looping. Well, there is not a big
-- execution time difference between part2a, part2b and part2c.
part2c :: String -> Int
part2c program = takeResult
                 . iterate next
                 $ (0, cycle motif, buildProg program)
  where
    lg = length motif

    next :: (Int, String, Map Char Int) -> (Int, String, Map Char Int)
    next (d, pat, prog) = (d+n, drop n pat, prog')
      where
        (n, instr) = nextInstruction lg prog (take lg pat)
        prog' = reduceProg instr prog

-- We can write a better solution… just iterate at most six times.
-- we can even do better using modular arithmetic…
-- and I wonder if we need to iterate at all.
part2d :: String -> Int
part2d program = takeResult
                 . iterate next
                 $ (0, cycle motif, buildProg program)
  where
    lg = length motif

    next (d, pat, prog) = (d+n', drop n pat, prog')
      where
        (n, instr) = nextInstruction lg prog (take lg pat)
        prog' = M.delete instr prog
        n' = n + (cnt-1) * lg
        cnt = fromMaybe
              (error ("part2: no such instruction: " <> show instr))
              (M.lookup instr prog)

takeResult :: [(Int, String, Map Char Int)] -> Int
takeResult [] = error "part2: no solution."
takeResult ((d,_,prog): xs)
  | M.null prog = d
  | otherwise   = takeResult xs


-- get the next instruxtion and the crossed distance
-- nextInstruction :: Int -> Map Char Int -> [Char] -> (Int, Char)
-- nextInstruction lg prog = \case
--   []     -> error "nextInstruction: the pattern is empty."
--   (x:xs) -> search (zip [lg,lg-1..1] (x : reverse xs))
--   where
--     search [] = error "nextInstruction: search: no instruction found."
--     search ((y,x):xs)
--       | M.member x prog = (y,x)
--       | otherwise       = search xs

-- alternative version using foldr
nextInstruction :: Int -> Map Char Int -> [Char] -> (Int, Char)
nextInstruction lg prog = \case
  []     -> error "nextInstruction: the pattern is empty."
  (x:xs) -> fromMaybe
            (error "nextInstruction: search: no instruction found.")
            (foldr search Nothing (zip [1..lg] (xs++[x])))
  where
    search _ m@(Just _)  = m
    search (y,x) Nothing
      | M.member x prog = Just (y,x)
      | otherwise       = Nothing

-- build the initial Map which represents the program.
buildProg :: String -> Map Char Int
buildProg s = M.fromListWith (+) [(c,1) | c <- s]

-- subtract one instruction from the program.
reduceProg :: Char -> Map Char Int -> Map Char Int
reduceProg instr = M.alter update instr
  where
    update = \case
      Nothing -> Nothing
      Just 1  -> Nothing
      Just n  -> Just (n-1)
