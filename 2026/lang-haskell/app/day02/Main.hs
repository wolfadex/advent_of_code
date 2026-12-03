module Main (main) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.List as List
import Data.Maybe (mapMaybe)
import Text.Read (readMaybe)

import qualified Lib

main :: IO ()
main =
    Lib.loadAndRespond $
        \input -> ( solve1 input, solve2 input )

colorMap :: Map Char Int
colorMap =
    Map.fromList
        [ ('r', 0)
        , ('o', 1)
        , ('y', 2)
        , ('g', 3)
        , ('b', 4)
        , ('v', 5)
        ]


colorSortMap :: Map Char Int
colorSortMap =
    Map.fromList
        [ ('r', 0)
        , ('v', 1)
        , ('b', 2)
        , ('g', 3)
        , ('y', 4)
        , ('o', 5)
        ]


distance :: String -> Int
distance input =
    sum $
        zipWith
            (\from to ->
                let
                    d = (colorMap Map.! to) - (colorMap Map.! from)
                in
                if d <= 0 then
                    6 + d
                else
                    d
            )
            ('r' : input)
            input


solve1 :: String -> Int
solve1 =
    distance


solve2 :: String -> Int
solve2 =
    distance . List.sortOn (colorSortMap Map.!)
