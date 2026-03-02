module Main where

import ListFunctions
import DataProcessor
import Numeric (showFFloat)

main :: IO ()
main = do
    putStrLn "map / filter / fold (from scratch)"
    demonstrateRequirementMapping

-- List functions first, student data problem second
demonstrateRequirementMapping :: IO ()
demonstrateRequirementMapping = do
    let numbers :: [Int]
        numbers = [1, 2, 3, 4, 5]
    let csvData =
            [ "101,John Pork,92.5"
            , "102,Bob McBobman,87.0"
            , "103,Bobby McBobbyman,95.5"
            , "104,Walt White,78.5"
            ]
    let students = parseCSV csvData

    -- Map
    putStrLn "\nMAP"
    putStrLn $ "original input:  " ++ show numbers
    putStrLn $ "original output: " ++ show (myMap (\x -> x * x) numbers)
    putStrLn "Problem to solve: parse/format student data from CSV"
    putStrLn "Solution output:"
    mapM_ (putStrLn . ("  " ++)) (myMap formatStudent students)

    -- Filter
    putStrLn "\nFILTER"
    putStrLn $ "original input:  " ++ show numbers
    putStrLn $ "original output: " ++ show (myFilter even numbers)
    putStrLn "Problem to solve: find the honor students (A- and above)"
    putStrLn $ "Solution output:  " ++ show (myMap name (studentsAboveGrade 90.0 students))

    -- Fold
    putStrLn "\nFOLD"
    putStrLn $ "original input:  " ++ show numbers
    putStrLn $ "original output: " ++ show (myFoldl (+) 0 numbers)
    putStrLn "Problem to solve: compute the class's average grade"
    putStrLn $ "Solution output:  " ++ showFFloat (Just 2) (calculateAverage students) ""
