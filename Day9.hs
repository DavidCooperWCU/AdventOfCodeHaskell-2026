-- Read file
module Main where

import System.IO -- for hFlush
import Data.Array.IO (IOUArray, newArray, readArray, writeArray, getBounds)
import Control.Monad.Loops (takeWhileM)

type I2DUArray e = IOUArray (Int, Int) e

-- this helps the compiler figure out the type when using map
read2DInt :: (I2DUArray Int) -> Int -> Int -> IO Int
read2DInt arr r c = readArray arr (r, c)

read2DChar :: (I2DUArray Char) -> (Int, Int) -> IO Char
read2DChar arr (r,c) = readArray arr (r, c)

read2DCharTree :: (I2DUArray Char) -> (Int, Int) -> IO Bool
read2DCharTree arr (r,c) = do
    x <- readArray arr (r, c)
    return (x == '#')

-- set up the rows and columns for the 2D array
-- then process the file
buildCharArray :: String -> IO (I2DUArray Char,Int,Int)
buildCharArray x = do
    let rows = lines x
    let nrow = length rows
    let ncol = length (head rows)
    grid <-  newArray ((-1,-1),(nrow,ncol)) ('\0')
    processFile 0 0 x grid
    return (grid,nrow,ncol)

-- recursively process one character at a time into the array
-- newline character will cause the column to advance
-- (this rotates the file, so rows and columns are fliped)
processFile :: Int -> Int -> String -> I2DUArray Char -> IO ()
processFile _ _ [] grid = return ()
processFile r c ('\n':xs) grid = processFile (r+1) 0 xs grid
processFile r c (x:xs) grid = do
    writeArray grid (r,c) x
    processFile r (c+1) xs grid

getUpdate :: [Bool] -> [Char] -> Char
getUpdate g (up:down:left:right:[])
    |  2 == sum [1 | x <- g, x] = case g of
        (True:True:xs) -> '|'
        (True:_:True:xs) -> 'J'
        (True:_:_:True:[]) -> 'L'
        (_:True:True:_) -> '7'
        (_:True:_:True:[]) -> 'F'
        (_:_:True:True:[]) -> '-'
        _ -> error "something is wrong."
    | (elem up "|7F") && (elem down "|LJ") = '|'
    | (elem left "-FL") && (elem right "-7J") = '-'
    | (elem left "-FL") && (elem down "|LJ") = '7'
    | (elem right "-7J") && (elem down "|LJ") = 'F'
    | (elem left "-FL") && (elem up "|F7") = 'J'
    | (elem right "-7J") && (elem up "|F7") = 'L'
    | otherwise = '.'
    
printTime :: Char -> Integer
printTime '|' = 2
printTime '-' = 3
printTime 'F' = 5
printTime '7' = 7
printTime 'L' = 11
printTime 'J' = 13
printTime _ = 0

computeTime :: I2DUArray Char -> (Int,Int) -> (Int,Int) -> IO Integer
computeTime grid (r,c) (rows,cols)
    | r >= rows = return 0
    | c >= cols = computeTime grid (r+1,0) (rows,cols)
    | otherwise = do
        val <- read2DChar grid (r,c)
        restTime <- computeTime grid (r,c+1) (rows,cols)
        return ((1 + (fromIntegral r) + ((fromIntegral c) * 1000)) * (printTime val) + restTime)

deduceTraces :: I2DUArray Char -> Int -> Int -> IO ()
deduceTraces grid r c = do
    val <- read2DChar grid (r,c)
    case val of
        '.' -> do
            up <- read2DChar grid (r-1, c)
            down <- read2DChar grid (r+1, c)
            left <- read2DChar grid (r, c-1)
            right <- read2DChar grid (r, c+1)
            let g = [elem up ".F7|",elem down ".LJ|", elem left ".LF-", elem right ".7J-"]
            let update = getUpdate g [up,down,left,right]
            writeArray grid (r,c) update
            deduceTraces grid r (c + 1)
        '\0' -> do 
            belowChar <- (read2DChar grid (r+1, 0))
            if (    belowChar == '\0') then return () else  deduceTraces grid (r+1) 0
        _ -> deduceTraces grid r (c+1)

printGrid :: I2DUArray Char -> (Int,Int) -> (Int,Int) -> IO ()
printGrid grid (r,c) (rows,cols)
    | c == cols = do 
        putChar '\n'
        printGrid grid (r+1,0) (rows,cols)
    | r == rows = return ()
    | otherwise = do
        curr <- read2DChar grid (r,c)
        putChar curr
        printGrid grid (r,c+1) (rows,cols)


-- 1. build the array from the file
-- 2. count all of the corners for each cell
-- 3. filter out all values that are \= 4 
part1 :: String -> IO Integer
part1 x = do
    (charGrid,nrow,ncol) <- buildCharArray x
    print(nrow,ncol)
    deduceTraces charGrid 0 0
    deduceTraces charGrid 0 0
    deduceTraces charGrid 0 0
    deduceTraces charGrid 0 0
    deduceTraces charGrid 0 0
    deduceTraces charGrid 0 0
    deduceTraces charGrid 0 0
    deduceTraces charGrid 0 0
    deduceTraces charGrid 0 0
    deduceTraces charGrid 0 0
    deduceTraces charGrid 0 0
    deduceTraces charGrid 0 0
    deduceTraces charGrid 0 0
    deduceTraces charGrid 0 0
    deduceTraces charGrid 0 0
    deduceTraces charGrid 0 0
    deduceTraces charGrid 0 0
    deduceTraces charGrid 0 0
    deduceTraces charGrid 0 0
    deduceTraces charGrid 0 0
    deduceTraces charGrid 0 0
    deduceTraces charGrid 0 0
    deduceTraces charGrid 0 0
    deduceTraces charGrid 0 0
    deduceTraces charGrid 0 0
    deduceTraces charGrid 0 0
    deduceTraces charGrid 0 0
    deduceTraces charGrid 0 0
    deduceTraces charGrid 0 0
    deduceTraces charGrid 0 0
    deduceTraces charGrid 0 0
    deduceTraces charGrid 0 0
    deduceTraces charGrid 0 0
    
    
    printGrid charGrid (0,0) (nrow,ncol)
    computeTime charGrid (0,0) (nrow,ncol)
    




-- 1. build the array from the file
-- 2. count all of the rotated corners for each cell
-- 3. filter out all values that are \= 4 
part2 :: String -> IO Int
part2 x = return 0

main :: IO ()
main = do 
   putStr "Enter file name: "
   hFlush stdout
   name <- getLine
   file <- readFile name
   p1 <- part1 file
   putStr "part 1: "
   putStrLn (show p1)
   p2 <- part2 file
   putStr "part 2: "
   putStrLn (show p2)


-- bad code
rotatedCorners :: Int -> Int -> Int -> Int -> Int -> Int -> [(Int,Int)]
rotatedCorners nrow ncol r c n i 
 | (c+n+i) >= ncol = [((r),(c+i)),((r+i),(c+n)),          
                   ((r+n-i),(c)),((r+n),(c+n-i))]
 | otherwise = [((r),(c+i)),(r,(c+n+i)),          
                   ((r+n),(c)),((r+n),(c+n))]
-- | (c+n+i) >= ncol
-- | otherwise = [((c+i),(r)),((c+n+i),r),          
--                   ((c),(r+n)),((c+n),(r+n))]
