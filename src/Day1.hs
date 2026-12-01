module Day1 (main) where

import Misc (check,hist)
import Par4 (parse,Par,separated,nl,int)
import Data.List (sortBy)
import Data.Ord (comparing)

main :: IO ()
main = do
  sam <- parse gram <$> readFile "input/day1.sample"
  inp <- parse gram <$> readFile "input/day1.input"
  print ("day1, part1 (sample)", check 186276 $ part1 sam)
  print ("day1, part1", check 57062816 $ part1 inp)
  print ("day1, part2 (sample)", check 193050 $ part2 sam)
  print ("day1, part2", check 163021374 $ part2 inp)

part1 :: [Int] -> Int
part1 =  product . take 3 . map fst . reverse . sortBy (comparing snd)  . hist

part2 :: [Int] -> Int
part2 =  product . take 3 . map fst . sortBy (comparing snd) . hist

gram :: Par [Int]
gram = separated nl int
