module Main (main) where

import Data.IntMap (IntMap)
import qualified Data.IntMap as IM
import Data.Monoid (Sum(..))
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Text.Read (readMaybe)
import Data.List (sortOn)

parseId :: String -> Maybe Int
parseId = readMaybe

count :: [Int] -> IntMap (Sum Int)
count = IM.unionsWith mappend . map (`IM.singleton` 1)

day1_1 :: IntMap (Sum Int) -> Int
day1_1 counts = foldl' (*) 1 top3
  where
    top3 :: [Int]
    top3 = map fst . take 3 . reverse . sortOn snd . IM.toList $ counts

day1_2 :: IntMap (Sum Int) -> Int
day1_2 counts = foldl' (*) 1 bottom3
  where
    bottom3 :: [Int]
    bottom3 = map fst . take 3 . sortOn snd . IM.toList $ counts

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
