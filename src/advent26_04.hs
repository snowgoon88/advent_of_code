{-# LANGUAGE TupleSections #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Use tuple-section" #-}
module Main where

-- seems correct answer is 1688 :o)

-- import qualified MyParser as MP
-- import MyParser ( GridMap, readGrid, chunks )
-- import MyGrid (Pos, Size, DirVec, GridMapCore,
--                readGrid, addDir, isValidPos, chunks, showGrid, getValMap, allDir)
-- import qualified MyGrid as MG
-- import qualified MyCache as MC
-- import qualified MySolver as MS
-- ****** MyUtils: countTrue, groupLines

-- ****** Data.String.Utils ** split, join, startswith, replace, endsWith
-- import qualified Data.Map.Strict as Map
-- ****** Data.Char: digitToInt, isDigit, isHexDigit, toLower
-- import Text.Read (readMaybe)
-- import qualified Data.Massiv.Array as A
-- import Control.Monad ( fold )
-- ****** Data.Maybe: fromJust, fromMaybe, catMaybes, isNothing, listToMaybe, mapMaybe
import Data.Maybe ( mapMaybe )
-- ****** Data.Foldable ( foldl', foldlM )
import Data.Foldable (foldl')
-- ****** Data.IntSet: fromList, toList, split
-- import qualified Dat.IntSet as IS
-- import qualified Data.Map as Map
-- import qualified Data.IntMap.Strict as IMap
-- import qualified Data.Set as Set
-- import qualified Data.Vector as V
-- import qualified Linear.V2 as LV
-- ****** Data.List: find, sortOn, groupBy, sort, sortBy, group, delete, (\\), foldl', elemIndex
--                   intercalate, transpose, partition
-- ****** Data.List.Extra: splitOn, chunksOf
import Data.List.Extra (chunksOf)
-- import Data.Time.Clock.POSIX ( getPOSIXTime )
-- import Data.Char ( ord )
-- import Debug.Trace ( trace, traceM )
-- import Numeric ( readHex )
-- import qualified Control.Monad.Trans.State as St
-- import qualified Data.Bits as Bits

import System.Environment (getArgs)

-- *********************************************************************************** DEBUG
-- import Debug.Trace ( trace ) -- trace :: String > a -> a
-- traceThis :: (Show a) => a -> a
-- traceThis x = trace (show x) x
-- -- used as (1+2) `debug` "adding"'
-- debug :: c -> String -> c
-- debug = flip trace

-- import qualified Text.Megaparsec            as P
-- import qualified Text.Megaparsec.Char       as P
-- import qualified Text.Megaparsec.Char.Lexer as PP
-- import Data.Void (Void)

main :: IO ()
main = do
  putStrLn "********************************************************************************"
  putStrLn "** Advent 2026 - Day 04 Part 1 & 2                                          **"
  putStrLn "********************************************************************************"

  args <- getArgs
  content <- case args of
        [fileName] -> readFile ("Input26/" ++ fileName ++ ".txt")
        _ -> error "Error: prog need <fileName>.txt"
  -- content <- readFile "Input21/inputxx.txt"
  -- content <- readFile "Input21/testxx_1.txt"

  let pRes = sum $ map findMinCodeLength (lines content)
  putStrLn $ "Answer 1> " ++ show pRes

  -- putStrLn $ show (removeCtrlN content)
  let cRes = findMinCodeLength (removeCtrlN content)
  putStrLn $ "Answer 2> " ++ show cRes

  putStrLn "END"

-- *****************************************************************************
-- ********************************************************************** Part 1
-- *****************************************************************************

findMinCodeLength :: String -> Int
findMinCodeLength str = length $ head (mapMaybe (hasCode str) [1..])

hasCode :: String -> Int -> Maybe String
hasCode pat n = compatiblePattern (Just $ head cs) (tail cs)
  where cs = paddedChunksOf n pat

compatiblePattern :: Maybe String -> [String] -> Maybe String
compatiblePattern pat ps = foldl' mergePattern pat ps

paddedChunksOf :: Int -> String -> [String]
paddedChunksOf n pat = map (\p -> p ++ replicate (n - length p) '?') $ chunksOf n pat

mergePattern :: Maybe String -> String -> Maybe String
mergePattern p [] = p
mergePattern Nothing _ = Nothing
mergePattern (Just p1) p2 = traverse (uncurry mergeChar) (zip p1 p2)

mergeChar :: Char -> Char -> Maybe Char
mergeChar '?' c = Just c
mergeChar c '?' = Just c
mergeChar c1 c2
  | c1 == c2 = Just c1
  | otherwise = Nothing

-- *****************************************************************************
-- ********************************************************************** Part 2
-- *****************************************************************************

removeCtrlN :: String -> String
removeCtrlN "" = ""
removeCtrlN ('\n':cs) = removeCtrlN cs
removeCtrlN (c:cs) = c : removeCtrlN cs
