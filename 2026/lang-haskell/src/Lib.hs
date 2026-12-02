module Lib
    ( loadAndRespond
    ) where


import qualified System.Environment

loadAndRespond :: (String -> ( Int, Int )) -> IO ()
loadAndRespond toAnswers = do
    args <- System.Environment.getArgs
    case args of
        [inputFilePath] -> do
            input <- readFile inputFilePath
            let ( part1, part2 ) = toAnswers input
            putStrLn $ "Part 1: " <> (show part1)
            putStrLn $ "Part 2: " <> (show part2)
        _ ->
            putStrLn "Expected 1 arg: path to input file"
