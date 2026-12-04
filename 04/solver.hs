-- Brute force sufficient for part 1
import Data.List.Split (chunksOf)
import Data.List (isPrefixOf)
colors :: String
colors = "roygbv"

main :: IO ()
main = do
  contents <- fmap lines getContents
  print $ sum $ map prodCost contents

prodCost :: String -> Int
prodCost code = do
  let combos = enumCombos code
  minimum $ map codeCost combos

codeCost :: String -> Int
codeCost code = codeCostOf code 1

codeCostOf :: String -> Int -> Int
codeCostOf code c
  | hasCost code c = c
  | otherwise = codeCostOf code (c+1)

hasCost :: String -> Int -> Bool
hasCost code c = do
  let prefix = take c code 
  let chunks = chunksOf c code
  all (havePrefix prefix) chunks

-- not a correct name but whatever, the chunk has to be the prefix of what i called prefix
havePrefix :: String -> String -> Bool
havePrefix prefix chunk = isPrefixOf chunk prefix

enumCombos :: String -> [String]
enumCombos [] = [""]
enumCombos (c:cs)
  | c /= '?' = map (\comb -> c:comb) $ enumCombos cs
  | c == '?' = concatMap (\col -> map (\comb -> col:comb) combos) colors
  where combos = enumCombos cs
