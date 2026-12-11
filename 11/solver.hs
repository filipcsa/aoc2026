import Text.Regex.TDFA ( (=~), AllMatches(getAllMatches), AllTextMatches (getAllTextMatches) )
import Data.List.Split (splitOn)
import qualified Data.Set as S
import Data.List (nub)
import Text.Printf (printf)

data COND = CGT Int | CLT Int | None deriving Show
data CMD = AddToAcc Int COND | SubAccFrom Int COND deriving Show

itemNum :: Int
itemNum = 2026

main :: IO ()
main = do
  contents <- fmap lines getContents
  let cmds = map parseCMD contents
  let acc = foldl applyCmd itemNum cmds
  let revCmdIndices = reverse $ [0 .. length cmds - 1]
  validInputs <- applyBackwards cmds revCmdIndices [2026]
  print $ length validInputs

applyBackwards :: [CMD] -> [Int] -> [Int] -> IO [Int]
applyBackwards allCmds [] outputs = return outputs
applyBackwards allCmds (cmdIdx:cmdIndices) outputs = do
  printf "cmdIdx %d numOuts %d" cmdIdx (length outputs)
  let currCmd = allCmds !! cmdIdx
  let allFollowing = drop cmdIdx allCmds
  let inputCandidates = applyBackwards' outputs currCmd
  let inputs = nub $ filter (\ic -> (foldl applyCmd ic allFollowing) == 2026) inputCandidates
  applyBackwards allCmds cmdIndices inputs


  -- print acc
  -- print $ foldl applyCmd 412 cmds

applyBackwards' :: [Int] -> CMD -> [Int]
applyBackwards' outputs (AddToAcc n cond) = do
  let inputsAssumingCond = map (\o -> o - n) outputs
  nub $ concatMap 
        (\(i,o) -> if condApplies cond i then [i,o] else [o])
        (zip inputsAssumingCond outputs)
applyBackwards' outputs (SubAccFrom n cond) = do
  let inputsAssumingCond = map (\o -> n - o) outputs
  nub $ concatMap 
        (\(i,o) -> if condApplies cond i then [i,o] else [o])
        (zip inputsAssumingCond outputs)
  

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


