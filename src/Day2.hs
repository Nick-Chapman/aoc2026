module Day2 (main) where

import Misc (check)
import Data.List (sortBy)
import Data.Ord (comparing)

main :: IO ()
main = do
  inp <- readFile "input/day2.input"
  print ("day2, part1 (sampleA)", check 11 $ part1 "roygbv")
  print ("day2, part1 (sampleB)", check 30 $ part1 "vbgyor")
  print ("day2, part1 (sampleC)", check 35 $ part1 "vvvvvv")
  print ("day2, part1", check 3559 $ part1 inp)
  print ("day2, part2 (sampleA)", check 32 $ part2 "rybryb")
  print ("day2, part2 (sampleB)", check 33 $ part2 "vrvbvg")
  print ("day2, part2 (sampleC)", check 55 $ part2 "groovyyoyo")
  print ("day2, part2 (sampleD)", check 103 $ part2 "roygbvroygbvroygbv")
  print ("day2, part2", check 5833 $ part2 inp)

part1 :: String -> Int
part1 s = sum [ dist x y | (x,y) <- zip ('r':s) s ]
  where
    dist x y = (5 + pos y - pos x) `mod` 6 + 1

part2 :: String -> Int
part2 = part1 . sortBy (comparing pos')
  where pos' x = (6 - pos x) `mod` 6

pos :: Char -> Int
pos = \case 'r' -> 0; 'o' -> 1; 'y' -> 2; 'g' -> 3; 'b' -> 4; 'v' -> 5; _ -> undefined
