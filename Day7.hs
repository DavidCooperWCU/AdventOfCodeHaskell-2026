-- Read file
module Main where

import System.IO -- for hFlush
import Numeric (showOct)
import qualified Data.IntSet as Set
import qualified Data.HashMap.Strict as HM
import qualified Data.Bimap as BHM
import Data.List (foldl')
import Data.List.Split


type Values = HM.HashMap String (Int,Int)
type Functions = HM.HashMap String String 


insertFunc :: Functions  ->String ->  Functions
insertFunc funcs x  = HM.insert name func funcs
    where parts = splitOn " is " x
          name = parts !! 0
          func = parts !! 1

processFunc :: String -> Functions -> Values -> IO ((Int,Int),Values)
processFunc funcName funcs vals = case (HM.lookup funcName vals, HM.lookup funcName funcs) of 
    (Just gx,_) ->  return (gx,vals) 
    (Nothing,Just gy) 
        | (take 2 gy) == "at" -> do
            let valStr =  ("("++((splitOn "at " gy) !! 1)++")") 
            -- print(valStr)
            let val = read valStr :: (Int,Int)
            return (val, HM.insert funcName val vals)
        | (head gy) == 'b' -> do
            let between = (splitOn "between " gy) !! 1
            let parts = (splitOn " and " between)
            let lName = parts !! 0
            let rName = parts !! 1
            ((ll,lr),lvals) <- processFunc lName funcs vals
            ((rl,rr),rvals) <- processFunc rName funcs lvals
            let val = ((ll+rl) `div` 2,(lr+rr) `div` 2) :: (Int,Int)
            let newVals = HM.insert funcName val rvals
            return (val,newVals)
        | otherwise -> do
            let gys = [x | x <- gy, x/='+']
            let from = splitOn " from " gys
            let parts = splitOn "," (from !! 0)
            let llstr = (parts!!0)
            let lrstr = (parts!!1)
            -- print (llstr,lrstr)
            let (ll,lr) = (read llstr ::Int, read lrstr::Int)
            let rname = from !! 1
            ((rl,rr),rvals) <- processFunc rname funcs vals
            let val = ((ll+rl),(lr+rr))
            let newVals = HM.insert funcName val rvals
            return (val, vals)
    (Nothing, Nothing) -> error (funcName ++ " doesn't exist")


    
part1 :: [String] -> IO (Int,Int)
part1 x = do
    let funcs = foldl' insertFunc HM.empty x
    --print(funcs)
    (val,vals) <- processFunc "SHOVEL" funcs HM.empty
    
    
    return val


-- countRepeats for the whole file without newlines
part2 :: [String] -> IO (Int,Int)
part2 x = do
    let funcs = foldl' insertFunc HM.empty x
    --print(funcs)
    (val,vals) <- processFunc "X" funcs HM.empty
    
    
    return val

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


