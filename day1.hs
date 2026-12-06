import Data.List (sort, sortOn, group)

mpyThreeNumbers:: [Int] -> Int
mpyThreeNumbers (x:y:z:xs) = x*y*z
mpyThreeNumbers (x:y:[]) = x*y
mpyThreeNumbers (x:[]) = x
mpyThreeNumbers [] = 1

part1 :: [Int] -> Int
part1 = mpyThreeNumbers . map head . reverse . sortOn length . group . sort

part2 :: [Int] -> Int
part2 = mpyThreeNumbers . map head . sortOn length . group . sort 

solve :: [Int]-> (Int,Int)
solve inp = (part1 inp, part2 inp)

input :: String -> [Int]
input = (map read . words)

main = interact (show.solve.input)
