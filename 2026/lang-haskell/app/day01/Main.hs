module Main (main) where

import qualified Data.Map.Strict as Map
import qualified Data.List as List
import Data.Maybe (mapMaybe)
import Text.Read (readMaybe)

import qualified Lib

main :: IO ()
main =
    Lib.loadAndRespond $
        \input ->
            let
                nums =
                    fmap fst
                        $ List.sortOn (\(_, count) -> count)
                        $ Map.assocs
                        $ foldr (Map.alter initOrInc) Map.empty
                        $ strsToInts
                        $ lines input
            in
            ( solve1 nums, solve2 nums )


strsToInts :: [String] -> [Int]
strsToInts = mapMaybe (readMaybe :: (String -> Maybe Int))


initOrInc :: Maybe Int -> Maybe Int
initOrInc count =
    case count of
        Just n -> Just (n + 1)
        Nothing -> Just 1


solve1 :: [Int] -> Int
solve1 =
   product . List.take 3 . reverse


solve2 :: [Int] -> Int
solve2 =
    product . List.take 3
