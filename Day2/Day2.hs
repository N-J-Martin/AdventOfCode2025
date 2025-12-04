import qualified Data.Text (splitOn, Text, pack, unpack)
import Text.XHtml (base, name)
import Data.Data (Data)
import qualified Data.Text as Data

input :: IO String
input  = readFile "Day2Input.txt"

tToInt :: String -> Int
tToInt x = read x

getRanges :: Data.Text.Text -> (Int, Int)
getRanges x = do
                let r = Data.Text.splitOn (Data.Text.pack "-") x
                let lb = tToInt (Data.Text.unpack (r !! 0))
                let ub = tToInt (Data.Text.unpack (r !! 1))
                (lb , ub)

double :: String -> String -> Bool
double [] [] = True
double (a: as) (b: bs) | a == b = double as bs
                        |otherwise = False
double _ _ = False

predouble :: String -> Bool
predouble x = do
    let (f, b) = splitAt (div (length x) 2) x
    double f b

count :: Int -> Int -> Int -> Int -> Int
count n curr lb ub | curr > ub = n
                   | otherwise = if predouble (show curr) then count (n+curr) (curr+1) lb ub else count n (curr+1) lb ub

repeats :: String -> String ->  Bool
repeats [] o = False
repeats p o = do 
                let mult  = div (length o) (length p)
                if concat (replicate mult p) == o then True else repeats (init p) o

count2 :: Int -> Int -> Int -> Int -> Int
count2 n curr lb ub | curr > ub = n
                   | otherwise = if repeats (fst (splitAt (div (length (show curr)) 2) (show curr))) (show curr) then count2 (n+curr) (curr+1) lb ub else count2 n (curr+1) lb ub

total :: [Data.Text.Text] -> Int -> Int
total [] n = n
total (x: xs) n = do 
                        let (lb, ub) = getRanges x  
                        total xs (count2 n lb lb ub)              
run :: IO Int
run = do
        i <- input
        let s = Data.Text.splitOn (Data.Text.pack ",") (Data.Text.pack i)
        return (total s 0)
