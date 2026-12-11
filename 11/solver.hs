import Text.Regex.TDFA ( (=~), AllMatches(getAllMatches), AllTextMatches (getAllTextMatches) )
import Data.List.Split (splitOn)
import qualified Data.Set as S
import Data.List (insert, nub, sortOn)
import Text.Printf (printf)

data COND = CGT Int | CLT Int | None deriving Show
data CMD = AddToAcc Int COND | SubAccFrom Int COND deriving Show
type Range = (Int, Int)
type RangeCount = (Range, Int) -- how many ways we can get the nums in the range

main :: IO ()
main = do
  contents <- fmap lines getContents
  let cmds = map parseCMD contents
  print $ foldl applyCmd 2026 cmds
  let rangeCounts = foldl applyCmd2 [((minBound `div` 2, maxBound `div` 2), 1)] cmds
  let validRanges = filter (\((lb,ub),_) -> lb <= 2026 && 2026 <= ub) rangeCounts
  print $ sum $ map snd validRanges

applyCmd2 :: [RangeCount] -> CMD -> [RangeCount]
applyCmd2 rangeCounts cmd = mergeRanges $ sortOn (\((lb,_),_) -> lb) $ concatMap (applyCmdToRangeCount cmd) rangeCounts

mergeRanges :: [RangeCount] -> [RangeCount]
mergeRanges ( ((lb1,ub1),o1) : ((lb2,ub2),o2) : rest)
  | ub1 < lb1 = mergeRanges (((lb2,ub2),o2) : rest) -- skip malformed
  | lb2 <= ub1 = do
    let minUB = min ub1 ub2
    let maxUB = max ub1 ub2
    let oLeft = if ub1 > ub2 then o1 else o2 
    ((lb1, lb2-1),o1) : ((lb2, minUB), o1+o2) : mergeRanges (insert ((minUB+1, maxUB), oLeft) rest)
  | otherwise = ((lb1,ub1),o1) : mergeRanges (((lb2,ub2),o2) : rest)
mergeRanges rest = rest

applyCmdToRangeCount :: CMD -> RangeCount -> [RangeCount]
applyCmdToRangeCount (AddToAcc n cond) ((lb, ub), o) = case cond of
  None -> [((lb+n,ub+n), o)]
  (CGT k) -> 
    if k < lb then [((lb+n,ub+n), o)]
    else if k < ub 
      then [((lb,k), o), ((k+1+n, ub+n),o)]
    else [((lb,ub), o)]
  (CLT k) ->
    if k < lb then [((lb,ub), o)]
    else if k <= ub 
      then [((lb+n, k-1+n), o), ((k, ub), o)]
    else [((lb+n,ub+n), o)]
applyCmdToRangeCount (SubAccFrom n cond) ((lb,ub),o) = case cond of
  None -> [((n-ub, n-lb), o)]
  (CGT k) -> 
    if k < lb then [((n-ub, n-lb), o)]
    else if k < ub
      then [((lb, k),o), ((n-ub, n-(k+1)),o)]
    else [((lb,ub), o)]
  (CLT k) ->
    if k < lb then [((lb,ub), o)]
    else if k <= ub
      then [((n-(k-1), n-lb),o), ((k,ub),o)]
    else [((n-ub, n-lb),o)]



applyCmd :: Int -> CMD -> Int
applyCmd acc (AddToAcc n cond)
  | condApplies cond acc = acc + n
  | otherwise = acc
applyCmd acc (SubAccFrom n cond)
  | condApplies cond acc = n - acc
  | otherwise = acc

condApplies :: COND -> Int -> Bool
condApplies None _ = True
condApplies (CGT n) acc = acc > n
condApplies (CLT n) acc = acc < n

parseCMD :: String -> CMD
parseCMD str = do
  let actualCmd = drop 6 str
  let cmdAndCond = splitOn " if " actualCmd
  let cond = if length cmdAndCond > 1 then parseCOND (cmdAndCond !! 1) else None
  case head cmdAndCond of 
    s  | [[_, toAdd]] <- str =~ "acc \\+ (-?[0-9]+)" -> AddToAcc (read toAdd) cond
       | [[_, subFrom]] <- str =~ "(-?[0-9]+) - acc" -> SubAccFrom (read subFrom) cond

parseCOND :: String -> COND
parseCOND str
  | [[_, n]] <- str =~ "acc < (-?[0-9]+)" = CLT (read n)
  | [[_, n]] <- str =~ "acc > (-?[0-9]+)" = CGT (read n)


