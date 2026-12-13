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
import qualified MyGrid as MG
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
-- import Data.Maybe ( catMaybes, fromMaybe )
-- ****** Data.Foldable ( foldl', foldlM )
-- ****** Data.IntSet: fromList, toList, split
-- import qualified Dat.IntSet as IS
-- import qualified Data.Map as Map
-- import qualified Data.IntMap.Strict as IMap
-- import qualified Data.Set as Set
-- import qualified Data.Vector as V
-- import qualified Linear.V2 as LV
-- ****** Data.List: find, sortOn, groupBy, sort, sortBy, group, delete, (\\), foldl', elemIndex
--                   intercalate, transpose, partition
import Data.List (sort)
-- ****** Data.List.Extra: splitOn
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
  putStrLn "** Advent 2026 - Day 03 Part 1 & 2                                          **"
  putStrLn "********************************************************************************"

  args <- getArgs
  content <- case args of
        [fileName] -> readFile ("Input26/" ++ fileName ++ ".txt")
        _ -> error "Error: prog need <fileName>.txt"
  -- content <- readFile "Input21/inputxx.txt"
  -- content <- readFile "Input21/testxx_1.txt"

  let coord = parseCoord (lines content)
  -- putStrLn $ show coord
  -- let s1 = nbSquareFrom (head coord) (tail coord)
  -- putStrLn $ show s1
  let pRes = countSquare hasSquare coord
  putStrLn $ "Answer 1> " ++ show pRes

  let cRes = countRotSquare coord
  putStrLn $ "Answer 2> " ++ show cRes

  putStrLn "END"

-- *****************************************************************************
-- ********************************************************************** Part 1
-- *****************************************************************************
parseCoord :: [String] -> [MG.Pos]
parseCoord str = sort $ map snd (snd $ MG.readCoord "." str)

-- first parameter is the pertinent hasSquare or hasRotSquare function
countSquare :: (MG.Pos -> [MG.Pos] -> Bool) -> [MG.Pos] -> Int
countSquare _ [] = 0
countSquare hasS coord = nbSquareFrom hasS (head coord) (tail coord) + countSquare hasS (tail coord)

nbSquareFrom :: (MG.Pos -> [MG.Pos] -> Bool) -> MG.Pos -> [MG.Pos] -> Int
nbSquareFrom _ _ [] = 0
nbSquareFrom hasS c cs = asInt (hasS c cs) + nbSquareFrom hasS c (tail cs)
  where
    asInt True = 1
    asInt False = 0

hasSquare :: MG.Pos -> [MG.Pos] -> Bool
hasSquare _ [] = False
hasSquare (r1,c1) ((r2,c2):xs) = r1 == r2 && elem (r1+size,c1) xs && elem (r1+size,c2) xs
  where size = c2 - c1

-- *****************************************************************************
-- ********************************************************************** Part 2
-- *****************************************************************************

countRotSquare :: [MG.Pos] -> Int
countRotSquare [] = 0
countRotSquare coord = nbRotSquareFrom coord (tail coord) + countRotSquare (tail coord)

nbRotSquareFrom :: [MG.Pos] -> [MG.Pos] -> Int
nbRotSquareFrom [] _ = 0
nbRotSquareFrom cs1 cs2 = sum $ map (asInt . hasRotSquare cs1) cs2
  where
    asInt True = 1
    asInt False = 0

hasRotSquare :: [MG.Pos] -> MG.Pos -> Bool
hasRotSquare [] _ = False
hasRotSquare ((r1,c1):cs) (r2,c2) = elem (r1+dc, c1-dr) cs && elem (r2+dc, c2-dr) cs
  where
    dr = r2 - r1
    dc = c2 - c1
