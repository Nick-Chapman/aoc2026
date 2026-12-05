module Day3 (main) where

import Misc (check)
import Par4 (parse,Par,separated,nl,alts,lit,many)
import Data.Set qualified as Set

main :: IO ()
main = do
  sam <- parse gram <$> readFile "input/day3.sample"
  inp <- parse gram <$> readFile "input/day3.input"
  print ("day3, part1 (sample)", check 5 $ length (part1 sam))
  print ("day3, part1", check 336 $ length (part1 inp))

data World = World { size :: Int, planted :: Pos -> Bool }
type Pos = (Int,Int)

gram :: Par World
gram = do
  let cell = alts [ do lit '.'; pure False, do lit '#'; pure True ]
  arr <- separated nl (many cell)
  let trees = Set.fromList
        [ (i,j)
        | (i,line) <- zip [0..] arr
        , (j,True) <- zip [0..] line
        ]
  let size = length arr
  let planted pos = pos `Set.member` trees
  pure World { size, planted }

part1 :: World -> [[Pos]]
part1 World {size,planted} = do
  [ [(a,c),(b,c),(a,d),(b,d)]
    | a <- [0..size-2]
    , c <- [0..size-2]
    , i <- [1 .. size-1]
    , let b = a + i
    , let d = c + i
    , planted (a,c)
    , planted (b,c)
    , planted (a,d)
    , planted (b,d)
    ]
