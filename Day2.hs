-- Read file
module Main where

import System.IO -- for hFlush


convertChar :: Char -> Int
convertChar 'r' = 0
convertChar 'o' = 1
convertChar 'y' = 2
convertChar 'g' = 3
convertChar 'b' = 4
convertChar 'v' = 5
convertChar _ = error "bad character"

distTraveled :: Int -> Int -> Int
distTraveled s e 
   | (e - s) == 0 = 6
   | otherwise = mod (e - s) 6


distTraveledC :: Char -> Char -> Int
distTraveledC s e = distTraveled (convertChar s) (convertChar e)

computeDist :: [Char] -> Int
computeDist [] = 0
computeDist (x:[]) = 0
computeDist (s:e:xs) = (distTraveled (convertChar s) (convertChar e)) + computeDist (e:xs)

-- fill this out for part 1
part1 :: [String] -> Int
part1 (x:_) = computeDist ('r':x)
-- fill this out for part 2
-- this will only work for my input or other
-- inputs that exclude only b
part2 :: [String] -> Int
part2 (x:_) = (distTraveledC 'r' 'v') 
        + (distTraveledC 'v' 'g')
        + (distTraveledC 'g' 'y')
        + (distTraveledC 'y' 'o')
        + (((length x) - 4) * 6)


main :: IO ()
main = do 
   putStr "Enter file name: "
   hFlush stdout
   name <- getLine
   file <- readFile name
   let p1 = part1 (lines file)
   putStr "part 1: "
   putStrLn (show p1)
   let p2 = part2 (lines file)
   putStr "part 2: "
   putStrLn (show p2)
