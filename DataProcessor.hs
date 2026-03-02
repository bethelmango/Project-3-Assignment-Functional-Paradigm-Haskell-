module DataProcessor where

import ListFunctions

-- Data types for student records
data Student = Student
    { studentId :: Int
    , name :: String
    , grade :: Double
    } deriving (Show, Eq)

-- Parses a CSV line into a Student record
parseStudent :: String -> Maybe Student
parseStudent line = 
    case splitBy ',' line of
        [idStr, nameStr, gradeStr] -> 
            case (readMaybeInt idStr, readMaybeDouble gradeStr) of
                (Just sid, Just g) -> Just (Student sid (trim nameStr) g)
                _ -> Nothing
        _ -> Nothing

-- Split string by delimiter using recursion
splitBy :: Char -> String -> [String]
splitBy delim str = splitHelper delim str ""
  where
    splitHelper :: Char -> String -> String -> [String]
    splitHelper _ [] acc = [reverseList acc]
    splitHelper d (x:xs) acc
        | x == d    = reverseList acc : splitHelper d xs ""
        | otherwise = splitHelper d xs (x:acc)

-- Trim whitespace from string
trim :: String -> String
trim s = reverseList (dropWhile isSpace (reverseList (dropWhile isSpace s)))
  where
    isSpace c = c == ' ' || c == '\t' || c == '\n' || c == '\r'

-- Safe read functions
readMaybeInt :: String -> Maybe Int
readMaybeInt s = case reads s of
    [(val, "")] -> Just val
    _ -> Nothing

readMaybeDouble :: String -> Maybe Double
readMaybeDouble s = case reads s of
    [(val, "")] -> Just val
    _ -> Nothing

-- Parse CSV data into Student list using custom map and fold
parseCSV :: [String] -> [Student]
parseCSV csvLines =
    myFoldr keepValid [] (myMap parseStudent csvLines)
  where
    keepValid (Just student) acc = student : acc
    keepValid Nothing acc = acc

-- Calculates average grade using custom fold
calculateAverage :: [Student] -> Double
calculateAverage [] = 0.0
calculateAverage students = 
    let total = myFoldl (\acc s -> acc + grade s) 0.0 students
        count :: Int
        count = myFoldl (\acc _ -> acc + 1) 0 students
    in total / fromIntegral count

-- Finds students with grade above threshold using custom filter
studentsAboveGrade :: Double -> [Student] -> [Student]
studentsAboveGrade threshold = myFilter (\s -> grade s >= threshold)

-- Formats student record as string
formatStudent :: Student -> String
formatStudent s = 
    "ID: " ++ show (studentId s) ++
    " | Name: " ++ name s ++
    " | Grade: " ++ show (grade s)
