module Elections where

elections2010 :: [(Subjekt, Int)]
elections2010 = [
    (Strana "Smer-SD", 880111), (Strana "SDKU-DS", 390042),
    (Strana "SaS", 307287), (Strana  "KDH", 215755),
    (Strana "Most-Hid", 205538), (Strana "SNS", 128490),
    (Strana "SMK", 109638), (Strana "LS-HZDS", 109480),
    (Strana "SDL", 61137), (Strana "LSNS", 33724),
    (Strana "KSS", 21104), (Strana "Unia", 17741),
    (Strana "Paliho Kapurkova", 14576), (Strana "EDS", 10332),
    (Strana "ND", 7962), (Strana "SRK", 6947),
    (Strana "ZRS", 6196), (Strana "AZEN", 3325)]

elections2020 :: [(Subjekt, Int)]
elections2020 = [
    (Strana "OLANO", 721166), (Strana "SMER-SD", 527172),
    (Strana "Sme rodina", 237531), (Strana  "LSNS", 229660),
    (Koalicia ["PS", "Spolu"], 200780), (Strana "SaS", 179246),
    (Strana "Za ludi", 166325), (Strana "KDH", 134099),
    (Strana "MKS", 112662), (Strana "SNS", 91171),
    (Strana "Dobra volba", 88220), (Strana "Vlast", 84507),
    (Strana "Most-HID", 59174), (Strana "Socialisti.sk", 15925),
    (Strana "Mame toho dost!", 9260), (Strana "SLS", 8191),
    (Strana "DS", 4194), (Strana "SOLIDARITA", 3296),
    (Strana "SNK", 2018), (Strana "SHO", 1966),
    (Strana "Hlas ludu", 1887), (Strana "PSN", 1261),
    (Strana "99%", 991), (Strana "Slovenska liga", 809)]

elections2023 :: [(Subjekt, Int)]
elections2023 = [
    (Strana "SMER-SD", 681017), (Strana "PS", 533136),
    (Strana "HLAS-SD", 436415), (Koalicia ["OLANO", "KU", "Za ludi"], 264137),
    (Strana "KDH", 202515), (Strana "SaS", 187645), (Strana "SNS", 166995),
    (Strana "Republika", 141099), (Strana "Aliancia", 130183),
    (Strana "Demokrti", 87006), (Strana "Sme rodina", 65673),
    (Strana  "LSNS", 25003), (Strana "KSS", 9867), (Strana "Pirati", 9358),
    (Strana "MM", 7935), (Strana "MF", 3468), (Strana "MySlovensko", 2786),
    (Strana "KARMA", 2407), (Strana "SOS", 2401), (Strana "SRDCE", 2315),
    (Strana "Princip", 1817), (Strana "Spravodlivost", 1335),
    (Strana "SHO", 1332), (Strana "VB", 1262), (Strana "SDKS-DS", 771)]


data Subjekt = Strana String | Koalicia [String] deriving (Show, Eq, Ord)

fst3 :: (a, b, c) -> a
fst3 (x, _, _) = x

snd3 :: (a, b, c) -> b
snd3 (_, x, _) = x

trd3 :: (a, b, c) -> c
trd3 (_, _, x) = x

electionResults :: [(Subjekt, Int)] -> [(Subjekt, Int)]
electionResults res = qsort(enoughmandats(mandats res))

qsort [] = []
qsort (x:xs) = qsort [(z, y) | (z, y) <- xs, y >= snd x] ++ [x] ++ qsort [(z, y) | (z, y) <- xs, y < snd x]

sumofall :: [(Subjekt, Int)] -> Integer
sumofall res = sum (map (fromIntegral . snd) res)

sumofthree :: [(Subjekt, Int, Int)] -> Int
sumofthree res = sum (map snd3 res)

repnum :: [(Subjekt, Int)] -> Int
repnum res =  round (fromIntegral(sumofall (firstround res)) / 151)

{-
isKoalicia :: Subjekt -> Bool
isKoalicia (Strana name) = False
isKoalicia (Koalicia names) = True
-}

enoughmandats :: [(Subjekt, Int, Int)] -> [(Subjekt, Int)]
enoughmandats res
    | sumofthree res > 150 = removemandats (mintomax res) ((sumofthree res) - 150)
    | sumofthree res < 150 = addmandats (maxtomin res) (150 - (sumofthree res))
    | otherwise = []

removemandats [] _ = []
removemandats ((b, c, d):xs) pos
    | pos > 0 = (b, c-1) : removemandats xs (pos-1)
    | otherwise = (b, c) : removemandats xs pos

addmandats [] _ = []
addmandats ((b, c, d):xs) pos
    | pos > 0 = (b, c+1) : addmandats xs (pos-1)
    | otherwise = (b, c) : addmandats xs pos

maxtomin [] = []
maxtomin (x:xs) = maxtomin [(z, y, i) | (z, y, i) <- xs, i >= trd3 x] ++ [x] ++ maxtomin [(z, y, i) | (z, y, i) <- xs, i < trd3 x]

mintomax [] = []
mintomax (a:as) = mintomax [(b, c, d) | (b, c, d) <- as, d < trd3 a] ++ [a] ++ mintomax [(b, c, d) | (b, c, d) <- as, d >= trd3 a]



    
mandats :: [(Subjekt, Int)] -> [(Subjekt, Int, Int)]
mandats res = [(subj, (div votes (repnum res)), (mod votes (repnum res))) | (subj, votes) <- (firstround res)]

members :: Subjekt -> Int
members (Strana _) = 0
members (Koalicia mem) = length mem


firstround res = a++b++c
    where
        a = [(subj, votes) | (subj, votes) <- res, fromIntegral votes >= (0.05 * fromIntegral (sumofall res)) && members subj == 0]
        b = [(subj, votes) | (subj, votes) <- res, fromIntegral votes >= (0.07 * fromIntegral (sumofall res)) && (members subj == 2 || members subj == 3)]
        c = [(subj, votes) | (subj, votes) <- res, fromIntegral votes >= (0.10 * fromIntegral (sumofall res)) && members subj >= 4]




--main = putStrLn (show (electionResults elections2020))