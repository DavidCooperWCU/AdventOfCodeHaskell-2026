-- Read file
module Main where

import System.IO -- for hFlush
import Numeric (showOct)
import qualified Data.IntSet as Set
import qualified Data.HashMap.Strict as HM
import qualified Data.Bimap as BHM
import Data.List (foldl')
import Data.List.Split

buildStrDestructive :: String -> Int -> Int -> (Int,String)
buildStrDestructive x c max
    | max <= ((length x) + c) = (c,x)
    | otherwise = buildStrDestructive ((tail x) ++ extension) (c+1) max
    where extension = reverse (take (c+1) x)

passwordAt :: Int  -> String -> Int -> String
passwordAt length fullStr start  = take length (drop (start-1) fullStr)

buildStr :: String -> Int -> Int -> String
buildStr x c max
    | max <= length x = x
    | otherwise = buildStr (x ++ extension) (c+1) max
    where extension = reverse (take (c+1) (drop c x))
    
part1 :: [String] -> IO String
part1 x = do
    let seedStr = x !! 0 
    print(seedStr)
    let startStr = x !! 1
    print(startStr)
    let lengthStr = x !! 2
    print(lengthStr)
    let seed = (splitOn ": " seedStr) !! 1
    print(seed)
    let start = read ((splitOn ": " startStr) !! 1) :: Int
    print(start)
    let length = read ((splitOn ": " lengthStr) !! 1) :: Int
    print(length)
    let fullStr = buildStr seed 0 (start + length+30000)
    -- print(fullStr)
    let result = passwordAt length fullStr (start) 
    let results = map (passwordAt length fullStr) [1..30000]
    let indexedResults = zip [1..30000] results
    -- print results
    let oneResult = [x | x <- indexedResults , (snd x) == "edebcaac"]
    print oneResult
    return result


-- countRepeats for the whole file without newlines
part2 :: [String] -> IO String
part2 x = do
    let seedStr = x !! 0 
    print(seedStr)
    let startStr = x !! 1
    print(startStr)
    let lengthStr = x !! 2
    print(lengthStr)
    let seed = (splitOn ": " seedStr) !! 1
    print(seed)
    let start = 1000000 + read ((splitOn ": " startStr) !! 1) :: Int
    print(start)
    let length = read ((splitOn ": " lengthStr) !! 1) :: Int
    print(length)
    let (i,fullStr) = buildStrDestructive seed 0 (length+start)
    let result =  passwordAt length fullStr (start-i)
    
    
    return result


main :: IO ()
main = do 
   putStr "Enter file name: "
   hFlush stdout
   name <- getLine
   file <- readFile name
   p1 <- part1 (lines file)
   putStr "part 1: "
   putStrLn (show p1)
   p2 <- part2 (lines file)
   putStr "part 2: "
   putStrLn (show p2)


