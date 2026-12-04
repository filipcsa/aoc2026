import Data.List.Split (chunksOf)
colors :: String
colors = "roygbv"

main :: IO ()
main = do
  contents <- fmap (concat .lines) getContents
  print $ minCost contents

minCost :: String -> Int
minCost code = head $ dropWhile (\c -> not $ isCostEligible code c) [1..]

isCostEligible :: String -> Int -> Bool
isCostEligible code c = do
  let part = take c code
  let chunks = chunksOf c code
  eligibleChunks part chunks

eligibleChunks :: [Char] -> [[Char]] -> Bool
eligibleChunks part [] = True
eligibleChunks part (chunk:chunks) = do
  case alignPartWithChunk part chunk of
    (Just part') -> eligibleChunks part' chunks
    Nothing -> False

alignPartWithChunk :: [Char] -> [Char] -> Maybe [Char]
alignPartWithChunk part [] = Just part
alignPartWithChunk (p:ps) (c:cs)
  | p == c = fmap (\pa -> p:pa) $ alignPartWithChunk ps cs
  | p == '?' = fmap (\pa -> c:pa) $ alignPartWithChunk ps cs
  | c == '?' = fmap (\pa -> p:pa) $ alignPartWithChunk ps cs
  | otherwise = Nothing
