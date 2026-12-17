-- Read file
module Main where

import System.IO -- for hFlush
import Numeric (showOct)
import qualified Data.IntSet as Set
import qualified Data.HashMap.Strict as HM
import qualified Data.Bimap as BHM
import Data.List (foldl')


type Grid = HM.HashMap Int [Int]
type Coords = BHM.Bimap Int (Int,Int) 

-- get the cardinality of a grid number
gridCard :: Grid -> Int -> Int
gridCard grid x = case (HM.lookup x grid) of
    Nothing -> 0
    Just gx -> length gx

getDegCoord :: Grid -> Coords -> Int -> (Int, Maybe (Int,Int))
getDegCoord grid coords node = case (HM.lookup node grid, 
                                     BHM.lookup node coords) of
    (Nothing,_) ->
        error ((show node) ++ "missing!")
    (Just gx, gy) ->
        (length gx, gy)

findNode :: Coords -> (Int,Int) -> Int
findNode coords loc =
    let coordList = BHM.toList coords
        nodeList = [node | (node,testLoc) <- coordList, loc==testLoc]
    in if (null nodeList) then -1 else head nodeList


insert :: Int -> Grid ->  Int  -> Grid
insert x grid y  = case (HM.lookup x grid, HM.lookup y grid) of
    (Nothing,Nothing) ->
        HM.insert x [y] (HM.insert y [x] grid) 
    (Just gx,Nothing) ->
        HM.insert x (y:gx) (HM.insert y [x] grid) 
    (Nothing,Just gy) ->
        HM.insert x [y] (HM.insert y (x:gy) grid)
    (Just gx,Just gy) ->
        HM.insert x (y:gx) (HM.insert y (x:gy) grid)

extract :: String -> (Int,[Int])
extract x = (left,right)
    where left = read (takeWhile (/='-') x) :: Int
          right = read ('[':(tail (dropWhile (/='-') x))++"]") :: [Int]

makeGrid :: Grid -> String -> Grid
makeGrid grid val = foldl' (insert x) grid ys
    where (x,ys) = extract val

connectedTo :: (Int,Int) -> Coords -> Grid -> Int -> Bool
connectedTo loc coords grid node = 
    let (Just gx) = HM.lookup node grid
        coordList = map (\x -> BHM.lookup x coords) gx
    in elem (Just loc) coordList

notPlaced :: Coords -> Int -> Bool
notPlaced coords node = (BHM.lookup node coords) == Nothing

findNextColNode :: Grid -> Coords -> Int -> Int
findNextColNode grid coords node =
    let (Just gx) = HM.lookup node grid
        (Just (row,col)) = BHM.lookup node coords
        connectedList = filter (notPlaced coords) (filter (connectedTo (row-1,col+1) coords grid) gx)
    in if null connectedList then (-1) else head connectedList


buildRow :: Grid -> Coords -> Int -> (Int, Int) -> Coords
buildRow grid coords node (row,col) 
    | row == 0 =
        let coord = BHM.insert node (row,col) coords
            (Just gx) = HM.lookup node grid
            (nextNode:_) = filter (\x -> (fst (getDegCoord grid coord x))<4 && (snd (getDegCoord grid coord x)) == Nothing) gx
        in if ((col /= 0) && ((gridCard grid node) == 2)) then buildRow grid coord (-1) (row+1,0) else buildRow grid coord (nextNode) (row,col+1)
    | node == -1 =
        let aboveNode = findNode coords (row-1,col) 
            (Just kids) = HM.lookup aboveNode grid
            currentList = [n | n <-kids, (BHM.lookup n coords) == Nothing]
        in if null currentList then coords else buildRow grid coords (head currentList) (row,col)
    | otherwise =
        let coord = BHM.insert node (row,col) coords
            nextNode = findNextColNode grid coord node
        in if nextNode == (-1) then buildRow grid coord (-1) (row+1,0) else buildRow grid coord nextNode (row,col+1)

-- plan:          
-- choose a corner, label it (0,0)
-- make one kid (0,1)
-- build the grid positions one row at a time
-- make the other kid (1,0)
-- from (0,1) and (1,0), the only node should be shared (1,1) 
-- once all of the grid positions are known select the center grid position
buildCoords :: Grid ->  (Int,[Int]) -> Coords
buildCoords grid (corner,kids) = 
    buildRow grid BHM.empty corner (0,0)
    
part1 :: [String] -> IO Int
part1 x = do
    let grid = foldl' makeGrid HM.empty x
    print(grid)
    let corners = [(x,ys) | (x,ys) <- (HM.toList grid), (length ys) == 2]
    print(corners)
    let coords = buildCoords grid (head corners) 
    print(coords)
    let valList = (BHM.keysR coords)
    let val = valList !! (div (length valList) 2)   
    let (Just node) = BHM.lookupR val coords

    --- for part 2
    let (Just x1) = BHM.lookup 1 coords
    let (Just x2) = BHM.lookup 2 coords
    let (Just x3) = BHM.lookup 3 coords
    let (Just x2026) = BHM.lookup 2026 coords
    
    print ((1,x1),(2,x2),(3,x3),(2026,x2026))
    --- to figure out indexing from the other direction
    print (length valList)
    
    return node


-- countRepeats for the whole file without newlines
part2 :: String -> IO Int
part2 x = return 0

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


