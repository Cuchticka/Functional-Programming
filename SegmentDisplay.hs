module SegmentDisplay where


numbers :: [[Int]]
numbers = [[1,2,3,5,6,7], [6,3], [1,3,4,5,7], [1,3,4,6,7], [2,3,4,6],
           [1,2,4,6,7], [2,4,5,6,7], [1,3,6], [1,2,3,4,5,6,7], [1,2,3,4,6]]

-- Funkcia na výpis číslice na 7-segmentovom displeji
printNumber :: Int -> Int -> IO ()
printNumber size num = putStr (sevenSegmentDisplay size num)

test :: IO ()
test = printNumber 7 1234567890


sevenSegmentDisplay :: Int -> Int -> String
sevenSegmentDisplay size num  = undefined
