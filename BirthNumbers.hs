module BirthNumbers where

import Data.Char
import Debug.Trace
data Date = Date Int Int Int deriving (Eq, Ord, Show) -- Year, Month, Day 
data Sex = Male | Female deriving (Eq, Show)


-- validBirthNumbers :: Date -> Sex -> [String]
validBirthNumbers date sex = addingnums date sex

--date = Date 24 10 25


--addingnums ::  Date -> Sex -> [String]
addingnums date@(Date y m d) sex
    | year < 10 = ["0" ++ show(birthnum) ++ "/" ++ (padding x) | x <- random]
    | otherwise = [show(birthnum) ++ "/" ++ (padding x) | x <- random]
    where
        random = [x | x <- secondpart 0, isValid (x+((firstpart date sex)*10000)) == True]
        birthnum = firstpart date sex
        year = mod y 100

padding :: Int -> String
padding num
    | num >= 100 && num < 1000 = "0" ++ show(num)
    | num >= 10 && num < 100 = "00" ++ show(num)
    | num <= 10 = "000" ++ show(num)
    | otherwise = show(num)

isValid :: Int -> Bool
isValid num
    | mod num 11 == 0 = True
    | otherwise = False

firstpart :: Date -> Sex -> Int
firstpart date@(Date y m d) sex
    | sex == Female = (year*10000)+((m+50)*100)+d
    | otherwise = (year*10000)+(m*100)+d
    where 
        year = mod y 100

secondpart :: Int -> [Int]
secondpart num
    | num < 10000 = num : secondpart (num+1)
    | otherwise = []

