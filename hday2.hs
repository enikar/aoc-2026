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
  printSolution "Part2" (part2c program)


part1 :: String -> Int
part1 program = fst (foldl' g (0, cycle motif) program)
  where
    lg = length motif

    g :: (Int, String) -> Char -> (Int, String)
    g (d, pat) instr =
         case elemIndex instr (take lg pat) of
              Just 0  -> (d+lg, pat)
              Just n' -> (d+n', drop n' pat)
              -- The next case shouldn't happen except if there is a bad
              -- instruction in the program.
              Nothing -> error "part1: instruction not found."

-- This a bit convoluted. I think I should simplify.
-- One way is to set index when searching the next instruction.
-- To accomplish this, we can use (zip [6,5..1] (x : reverse xs))
-- in the choose function. Then we don't need Sequence and elemIndex
part2a :: String -> Int
part2a program = loop next (0, cycle motif, buildProg program)
  where
    lg = length motif

    next :: (Int, [Char], Map Char Int) -> Either (Int, [Char], Map Char Int) Int
    next (d, pat, prog)
      | M.null prog  = Right d
      | otherwise = case elemIndex instr pat' of
          Nothing -> error "part2: instruction not found."
          Just 0  -> Left (d+lg, pat, prog')
          Just n  -> Left (d+n, drop n pat, prog')
      where
        pat' = take lg pat
        instr = case pat' of
          []     -> error "part2: pattern is empty."
          (x:xs) -> choose (viewr (Seq.fromList xs |> x))

        choose EmptyR = error "part2: pattern is empty."
        choose (xs :> x) = if M.member x prog then x else choose (viewr xs)

        prog' = reduceProg instr prog

-- That works. Now We can build a stream rather than use loop function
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

-- In Haskell streaming is better than looping. Well, there is not a big
-- execution time difference between part2a, part2b and part2c.
part2c :: String -> Int
part2c program = takeResult
                 . iterate next
                 $ (0, cycle motif, buildProg program)
  where
    takeResult []              = error "part2: no solution."
    takeResult ((d,_,prog):xs) = if M.null prog then d else takeResult xs

    lg = length motif

    next :: (Int, String, Map Char Int) -> (Int, String, Map Char Int)
    next (d, pat, prog) = (d+n, drop n pat, prog')
      where
        (n, instr) = nextInstruction lg prog (take lg pat)
        prog' = reduceProg instr prog

-- get the next instruction and the crossed distance
-- nextInstruction :: Int -> Map Char Int -> [Char] -> (Int, Char)
-- nextInstruction lg prog = \case
--   []     -> error "nextInstruction: the pattern is empty."
--   (x:xs) -> choose (zip [lg,lg-1..1] (x : reverse xs))
--   where
--     choose []         = error "nextInstruction: choose: no instruction found."
--     choose ((y,x):xs) = if M.member x prog then (y,x) else choose xs

-- an alternative version using foldr.
nextInstruction :: Int -> Map Char Int -> [Char] -> (Int, Char)
nextInstruction lg prog = \case
  []     -> error "nextInstruction: the pattern is empty."
  (x:xs) -> fromMaybe
            errNextInstr
            (foldr choose Nothing (zip [lg,lg-1..1] (x : reverse xs)))
  where
    errNextInstr = error "nextInstruction: next intruction not found."
    choose (y,x) Nothing
      | M.member x prog = Just (y,x)
      | otherwise       = Nothing
    choose _ m@(Just _) = m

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
