import qualified Data.Map as M
import Data.List (sortBy)
import Data.Function (on)

main :: IO ()
main = do
  contents <- fmap lines getContents
  let nums = map read contents :: [Int]
  let freqs = foldl countFreq M.empty nums
  let top3 = map fst $ take 3 $ sortBy (compare `on` (\p -> (-1)*(snd p))) (M.toList freqs) 
  print $ product top3
  let bot3 = map fst $ take 3 $ sortBy (compare `on` (\p -> snd p)) (M.toList freqs) 
  print $ product bot3

countFreq :: M.Map Int Int -> Int -> M.Map Int Int
countFreq freqs id
  | M.member id freqs = M.insert id (M.findWithDefault 0 id freqs + 1) freqs
  | otherwise = M.insert id 1 freqs
