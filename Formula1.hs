module Formula1 where


pointsScoring :: [Int]
pointsScoring = [25, 18, 15, 12, 10, 8, 6, 4, 2, 1]

data Driver = Driver { name :: String, points :: Int }
            deriving Show

--getValue list name = sum (map snd [x | x <- list, fst x == name])
f1Results :: [[String]] -> [(String, Int)]
f1Results [] = []
f1Results races = take 10 (qsort(sumTotalPoints races))

--sumPoints races driver = (driver, sum [ points | (name, points) <- concat (applyAll races), name == driver])

qsort [] = []
--qsort (x:xs) = qsort [y | y <- xs, y < x] ++ [x] ++ qsort [y | y <- xs, y >= x]
qsort (x:xs) = qsort [(z, y) | (z, y) <- xs, y >= snd x] ++ [x] ++ qsort [(z, y) | (z, y) <- xs, y < snd x]

sumTotalPoints :: [[String]] -> [(String, Int)]
sumTotalPoints races = map (\driver -> sumPoints races driver) (uniqueDrivers races)

sumPoints races driver = (driver, sum [ points | (name, points) <- concat (applyAll races), name == driver])

uniqueDrivers :: [[String]] -> [String]
uniqueDrivers races = filterUnique (concat races)

filterUnique :: [String] -> [String]
filterUnique [] = []
filterUnique (x:xs) = x : filterUnique (filter (/= x) xs)

applyAll [] = []
applyAll races@(rc:rs) = driverstoTouplets (addPoints rc pointsScoring) : applyAll rs

addPoints [] _ = [] 
addPoints _ [] = [] 
addPoints drivers@(dr:ds) pointsall@(pt:ps) = Driver { name = dr, points = pt } : addPoints ds ps 


driverstoTouplets [] = []
driverstoTouplets drivers = [(name d, points d) | d <- drivers]
