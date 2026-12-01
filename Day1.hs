module Main (main) where

import Data.IntMap (IntMap)
import qualified Data.IntMap as IM
import Data.List (sortOn)
import Data.Monoid (Sum(..))
import Data.Ord (Down(..))
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Text.Read (readMaybe)

parseId :: String -> Maybe Int
parseId = readMaybe

count :: [Int] -> IntMap (Sum Int)
count = IM.unionsWith mappend . map (`IM.singleton` 1)

base :: Ord a => ((Int, b) -> a) -> IntMap b -> Int
base f = foldl' (*) 1 . select
  where
    select = map fst . take 3 . sortOn f . IM.toList

day1_1 :: IntMap (Sum Int) -> Int
day1_1 = base $ Down . snd

day1_2 :: IntMap (Sum Int) -> Int
day1_2 = base snd

main :: IO ()
main = do
    args <- getArgs
    inputData <- case args of
        [inputFile] -> readFile inputFile
        _ -> hPutStrLn stderr "No input file!" >> exitFailure

    let optIds = traverse parseId (lines inputData)
    idCounts <- case optIds of
        Nothing -> hPutStrLn stderr "Input parse error" >> exitFailure
        Just ids -> return $ count ids

    putStr "Day 1-1: "
    print (day1_1 idCounts)

    putStr "Day 1-2: "
    print (day1_2 idCounts)
