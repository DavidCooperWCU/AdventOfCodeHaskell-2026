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


-- this problem has 4 corners for a square
-- rows and columns are flipped, but it doesn't
-- matter because it's a square
corners :: Int -> Int -> Int -> [(Int,Int)]
corners r c n = [((r),(c)),((r),(c+n)),          
                   ((r+n),(c)),((r+n),(c+n))]

-- count the corners with '#'
countCorners :: I2DUArray Char -> (Int, Int,Int)  -> IO Int
countCorners grid (r, c, n) = do
    val <- read2DChar grid (r,c)
    if (val /= '#') then return 0 else do
            nr <- (mapM (read2DChar grid) (corners r c n))
            return (length (filter (=='#') nr))

-- 1. build the array from the file
-- 2. count all of the corners for each cell
-- 3. filter out all values that are \= 4 
part1 :: String -> IO Int
part1 x = do
    (charGrid,nrow,ncol) <- buildCharArray x
    print(nrow,ncol)
    nr <- (mapM (countCorners charGrid) [(r,c,n) | r <-[0..(nrow-1)], c<- [0..(ncol-1)], n<-[1..(min (ncol-c-1) (nrow-r-1))]])
    return (length (filter (==4) nr))


rotatedCornersFlipped ::  Int -> Int -> Int -> Int -> [(Int,Int)]
rotatedCornersFlipped r c n i  = [((c+i),(r)),((c+n),(r+i)),          
                   ((c),(r+n-i)),((c+n-i),(r+n))]

-- count the rotated corners with '#'
countRotatedCorners :: I2DUArray Char -> (Int, Int,Int,Int)  -> IO Int
countRotatedCorners grid  (r, c, n,i) = do
    val <- read2DChar grid (r,c)
    nr <- (takeWhileM (read2DCharTree grid) (rotatedCornersFlipped r c n i))
    return (length  nr)


-- 1. build the array from the file
-- 2. count all of the rotated corners for each cell
-- 3. filter out all values that are \= 4 
part2 :: String -> IO Int
part2 x = do
    (charGrid,nrow,ncol) <- buildCharArray x
    print (nrow,ncol)
    -- nr <- (mapM (countRotatedCorners charGrid nrow ncol) [(r,c,n,i) | r <-[0..(nrow-1)], c<- [0..(ncol-1)], n<-[1..(min (ncol-c-1) (nrow-r-1))], i <-[0..(n-1)], (c + n) < (ncol),(r+n)<(nrow)])
    -- return (length (filter (==4) nr))
    foldM (\acc (r,c,n,i) -> do
        count <- (countRotatedCorners charGrid) 
        return $! if (count == 4) then acc + 1 else acc
        ) 0 [(r,c,n,i) | r <-[0..(nrow-1)], c<- [0..(ncol-1)], n<-[1..(min (ncol-c-1) (nrow-r-1))], i <-[0..(n-1)], (c + n) < (ncol),(r+n)<(nrow)]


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
