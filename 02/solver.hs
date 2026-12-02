import Data.List (sortOn)

main :: IO ()
main = do
  contents <- fmap lines getContents
  let instr = head contents
  let travelled = foldl travel 0 instr
  print travelled
  let travelled2 = foldl travel 0 (sortOn sortOrd instr)
  print travelled2

travel :: Int -> Char -> Int
travel p next = p  + walk ((p+1) `mod` 6) (posIn next)

walk :: Int -> Int -> Int
walk p1 p2 
  | p1 == p2 = 1 -- always move at least by one since we inc p1 in caller
  | otherwise = 1 + walk ((p1+1) `mod` 6) p2

posIn :: Char -> Int
posIn 'r' = 0
posIn 'o' = 1
posIn 'y' = 2
posIn 'g' = 3
posIn 'b' = 4
posIn 'v' = 5


sortOrd :: Char -> Int
sortOrd 'r' = 0
sortOrd 'v' = 1
sortOrd 'b' = 2
sortOrd 'g' = 3
sortOrd 'y' = 4
sortOrd 'o' = 5