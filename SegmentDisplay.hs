module SegmentDisplay where

numbers :: [[Int]]
numbers = [[1,2,3,5,6,7], [6,3], [1,3,4,5,7], [1,3,4,6,7], [2,3,4,6],
           [1,2,4,6,7], [2,4,5,6,7], [1,3,6], [1,2,3,4,5,6,7], [1,2,3,4,6]]

-- Funkcia na výpis číslice na 7-segmentovom displeji
--printNumber :: Int -> Int -> IO ()
--printNumber size num = putStr (sevenSegmentDisplay size num)

test :: IO ()
--test = printNumber 4 431
--test = putStr(unlines (segments 7 15))
test = putStr( unlines (segments 7 1234567890))


--sevenSegmentDisplay :: Int -> Int -> String
--sevenSegmentDisplay size num = unlines (segments size num)

--segments :: Int -> Int -> [String]
--segments size num = foldr1 (zipWith (++)) segmentList
    --where
       -- fillerList = filler size
       -- segmentList
       --  | length parsedNums == 1 = map (\n -> segment size (getSegments n)) parsedNums
       --  | otherwise = map (\n -> segment size (getSegments n) ++ fillerList) parsedNums
       -- parsedNums = parseDigits num
       -- getSegments n = numbers !! n


--segments :: Int -> Int -> [[String]]
segments size num = foldr1 (zipWith(++)) ((map (\n -> func n) parsedNums))
    where
        func n
         | n == last parsedNums = (segment size (getSegments n))
         | otherwise = zipWith (++) (segment size (getSegments n)) (filler (height))
        parsedNums = parseDigits num
        getSegments n = numbers !! n
        height = size*2-1


parseDigits :: Int -> [Int]
parseDigits 0 = []
parseDigits n = parseDigits (n `div` 10) ++ [n `mod` 10]

segment :: Int -> [Int] -> [String]
segment size num = 
    ((digg !! 0) ++ 
    (zipWith (++) (digg !! 1) (digg !! 2)) ++ 
    (digg !! 3) ++ 
    (zipWith (++) (digg !! 4) (digg !! 5)) ++ 
    (digg !! 6))
    where
      digg = digit size num

digit :: Int -> [Int] -> [[String]]
digit size nums = map digitLines [1..7]
  where
    digitLines num
      | num `elem` nums = renderSegment num size '*'
      | otherwise       = renderSegment num size ' '

renderSegment :: Int -> Int -> Char -> [String]
renderSegment num size char
    | num == 1 = seg1 size char
    | num == 2 = seg2 size char
    | num == 3 = seg3 size char
    | num == 4 = seg4 size char
    | num == 5 = seg5 size char
    | num == 6 = seg6 size char
    | num == 7 = seg7 size char
    | otherwise = replicate size (replicate (size + 2) ' ')

--segment size = unlines ((seg1 size '*') ++ (zipWith (++) (seg2 size '*') (seg3 size '*'))++ (seg4 size '*') ++ (zipWith (++) (seg5 size '*') (seg6 size '*')) ++ (seg7 size '*'))

seg1 size char = [(horizontalLine size char)] 
seg2 size char = replicate (size - 2) (fill size (verticalLine size char))
seg3 size char = replicate (size - 2) (verticalLine size char)
seg4 size char = [(horizontalLine size char)]
seg5 size char = replicate (size - 2) (fill size (verticalLine size char))
seg6 size char = replicate (size - 2) (verticalLine size char)
seg7 size char = [(horizontalLine size char)]
filler height = replicate (height) (emptyVertical)


--skusam size = unlines (lineH ++ (zipWith (++) lineVL lineVR)++ lineH)
   -- where
       -- lineH = [horizontalLine size char]
        --lineVL = replicate (size - 2) (verticalLineL size char)
        --lineVR = replicate (size - 2) (verticalLineR size char)




horizontalLine :: Int -> Char -> String
horizontalLine size char = " " ++ replicate (size-2) char ++ " "

verticalLine :: Int -> Char -> String
verticalLine size char = replicate (1) char

fill size str  = str ++ replicate (size - 2) ' '

emptyVertical = replicate (1) ' ' 



