module Day8 (main)
where

import System.IO
import Text.Read
import Control.Monad
import Data.Maybe
import Data.List

main = do
    handle <- openFile "inputs/Day8" ReadMode
    contents <- hGetContents handle
    print $ solvePart1 . parseInput $ contents
    hClose handle

parseInput :: String -> (String, Int, Int)
parseInput = toTuple . map (last . words) . lines  
    where toTuple [a, b, c] = (a, read b, read c)

solvePart1 :: (String, Int, Int) -> String
solvePart1 (seed, start, len) = solve 0 seed start len
    where
        solve step seed start len
            -- | unsafePerformIO (putStrLn ("Step " ++ show step ++ ": suffix=" ++ suffix ++ ". new seed=" ++ seed) >> return False) = undefined 
            | (length seed) > (start + len) = take len . drop (start - 1) $ seed
            | otherwise = solve (step + 1) (seed ++ suffix) start len
                where suffix = reverse . take (step + 1) . drop step $ seed