-- Read file
module Main where

import System.IO -- for hFlush

matchOne :: Int -> Char -> String -> Bool
matchOne n _ [] = True
matchOne n c (x:xs)
    | c == '?' = matchOne n x (drop (n-1) xs)
    | x == '?' = matchOne n c (drop (n-1) xs)
    | c == x = matchOne n c (drop (n-1) xs)
    | otherwise = False

match :: Int ->  String -> String -> Bool
match i test rest
   | (length test) == i = True
   | matchOne (length test) (head (drop i test)) (drop i rest) = match (i+1) test rest
   | otherwise = False


-- 1. for each n 1 to length xs, check take n xs drop n xs
countRepeats :: Int -> String -> Int
countRepeats n [] = 0
countRepeats n xs
    | n > length xs = error "n is larger than length of string"
    | n == length xs = n
    | match 0 (take n xs) (drop n xs) = n
    | otherwise = countRepeats (n+1) xs

part1 :: [String] -> IO Int
part1 x = do
    let sizes = map (countRepeats 1)  x
    print(sizes)
    return (sum sizes)

-- countRepeats for the whole file without newlines
part2 :: String -> IO Int
part2 x = return (countRepeats 1 x)

main :: IO ()
main = do 
   putStr "Enter file name: "
   hFlush stdout
   name <- getLine
   file <- readFile name
   p1 <- part1 (lines file)
   putStr "part 1: "
   putStrLn (show p1)
   p2 <- part2 (concat (lines file))
   putStr "part 2: "
   putStrLn (show p2)


-- bad code

matches :: String -> String -> Bool
matches test [] = True
matches test rest
    | not (match 0 test (take (length test) rest)) = False
    | otherwise = matches test (drop (length test) rest)
