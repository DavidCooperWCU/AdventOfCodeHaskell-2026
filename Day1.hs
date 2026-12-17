-- Read file
module Main where

import System.IO -- for hFlush

type Table = [(String,Int)]

makeTable :: [String] -> Table -> Table
makeTable [] table = table
makeTable (x:xs) [] = makeTable xs [(x,1)]
makeTable (x:xs) table 
    | x `elem` (fst (unzip table)) = makeTable xs ((head [(y,c+1) | (y,c)<-table , x==y]):[(z,c2)|(z,c2)<-table,z /= x])
    | otherwise = makeTable xs ((x,1):table)

tableRQSort :: Table -> Table
tableRQSort [] = []
tableRQSort ((x,c):xs) = tableRQSort [(y,c2)|(y,c2)<-xs,c < c2] ++ [(x,c)]
                         ++ tableRQSort [(y,c2)|(y,c2)<-xs,c >= c2]

-- fill this out for part 1
part1 :: [String] -> Int
part1 x = product [read y :: Int | y<-(take 3 (fst (unzip (tableRQSort (makeTable x [])))))]

-- fill this out for part 2
part2 :: [String] -> Int
part2 x = product [read y :: Int | y<-(drop len rSorted)]
   where rSorted = (fst (unzip (tableRQSort (makeTable x []))))
         len = (length rSorted) - 3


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
