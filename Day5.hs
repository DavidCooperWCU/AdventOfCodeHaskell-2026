-- Read file
module Main where

import System.IO -- for hFlush
import Numeric (showOct)
import qualified Data.IntSet as Set

betterButton :: String -> String -> String
betterButton y x = button x y

betterButtonLimited :: String -> String -> String
betterButtonLimited y x 
   | (length (button x y)) <= 4 = button x y
   | otherwise = y


button :: String -> String -> String
button ('[':x:']':[]) "0" = [x]
button ('[':x:']':[]) y  
   | (length y) >= 4 = y
   | otherwise       = y ++ [x]
button ('[':'*':_:']':[]) "0" = "0"
button ('[':'*':x:']':[]) y   = show ((read y :: Int) * (read [x] :: Int))
button ('[':'/':_:']':[]) "0" = "0"
button ('[':'/':x:']':[]) y   = show ((read y :: Int) `div` (read [x] :: Int))
button ('[':x:'-':'>':y:']':[]) [] = []
button ('[':x:'-':'>':y:']':[]) (z:zx) 
   | x == z = y : (button ('[':x:'-':'>':y:']':[]) zx)
   | otherwise = z : (button ('[':x:'-':'>':y:']':[]) zx)
button "[oct]" x 
    | (read x :: Int) >= 4096 = x
    | otherwise = showOct (read x :: Int) ""
button "[bksp]" "0" = "0"
button "[bksp]" [] = "0"
button "[bksp]" (_:[]) = "0"
button "[bksp]" x = take ((length x) - 1) x
button "no-button" x = x
button x _ = error x ++ " is unknown"

splitSpace :: String -> [String]
splitSpace [] = []
splitSpace (' ':x) = (takeWhile (/=' ') x) : (splitSpace (dropWhile (/= ' ') x))
splitSpace x = (takeWhile (/=' ') x) : (splitSpace (dropWhile (/= ' ') x))




zeroToNine :: String -> String
zeroToNine [] = []
zeroToNine ('0':xs) = '9':(zeroToNine xs)
zeroToNine (x:xs) = x:(zeroToNine xs)

oct :: String -> String
oct x = showOct (read x :: Int) ""




backspace :: String -> String
backspace "0" = "0"
backspace [] = "0"
backspace (_:[]) = "0"
backspace x = take ((length x) - 1) x

combos :: Int -> [a] -> [[a]]
combos 0 _  = [[]]
combos n xs = [x : ys | x <- xs, ys <- combos (n - 1) xs]

noButton :: String
noButton = "no-button"

processButtons :: [String] -> String
processButtons buttons = foldl  betterButton "0" buttons

processMoreButtons :: [String] -> String
processMoreButtons buttons = foldl  betterButtonLimited "0" buttons


processMoreButtonsInt :: [String] -> Int
processMoreButtonsInt buttons = read (processMoreButtons buttons) :: Int

generateResults :: [String] -> [String]
generateResults buttons = [processButtons [x,y,z] | x <- buttons, y <- (buttons++[noButton]), z <- (buttons++[noButton]), (y/=noButton || y==z)]

generateExtraResults :: [String] -> [String]
generateExtraResults buttons = [processMoreButtons [x,y,z,p,d,q,a,b,c,e] | x <- buttons, y <- (buttons++[noButton]), z <- (buttons++[noButton]), p <- (buttons++[noButton]),d <- (buttons++[noButton]),q <- (buttons++[noButton]),a <- (buttons++[noButton]),b <- (buttons++[noButton]),c <- (buttons++[noButton]),e <- (buttons++[noButton]), (y/=noButton || y==z && y==p && y==d && y==q),(z/=noButton ||  z==p && z==d && z==q),(p/=noButton ||  p==d && p==q),(d/=noButton ||  d==q)]
--generateExtraResults buttons = [processMoreButtons [x,y,z,p,d,q,a,b,c,e,f,g] | x <- buttons, y <- (buttons++[noButton]), z <- (buttons++[noButton]), p <- (buttons++[noButton]),d <- (buttons++[noButton]),q <- (buttons++[noButton]),a <- (buttons++[noButton]),b <- (buttons++[noButton]),c <- (buttons++[noButton]),e <- (buttons++[noButton]),f <- (buttons++[noButton]),g <- (buttons++[noButton]), (y/=noButton || y==z && y==p && y==d && y==q),(z/=noButton ||  z==p && z==d && z==q),(p/=noButton ||  p==d && p==q),(d/=noButton ||  d==q)]

generateComboResults :: [[String]] -> [String]
generateComboResults combo = [processMoreButtons comb | comb <- combo]


convertResults :: [String] -> [Int]
convertResults x = [read y :: Int | y <- x] 

part1 :: String -> IO Int
part1 x = do
    let buttons = (splitSpace x) 
    print(buttons)
    let results = generateResults buttons
    --print(results)
    let intResults = convertResults results
    --print(intResults)
    let resultsSet = Set.fromList intResults
    let uniqueResults = Set.toList resultsSet
    --print(uniqueResults)
    return (sum uniqueResults)


-- countRepeats for the whole file without newlines
part2 :: String -> IO Int
part2 x = do
    let buttons = (splitSpace x) 
    print(buttons)
    let combo = concat [combos n buttons |n <- [1..9] ]
    --print(combo)
    let resultsSet = Set.fromList (map processMoreButtonsInt combo)
    --print(results)
    --let intResults = convertResults results
    --print(intResults)
    --let resultsSet = Set.fromList intResults
    let uniqueResults = Set.toList resultsSet
    --print(uniqueResults)
    return (sum uniqueResults)
    --return 0

main :: IO ()
main = do 
   putStr "Enter file name: "
   hFlush stdout
   name <- getLine
   file <- readFile name
   p1 <- part1 (concat (lines file))
   putStr "part 1: "
   putStrLn (show p1)
   p2 <- part2 (concat (lines file))
   putStr "part 2: "
   putStrLn (show p2)


