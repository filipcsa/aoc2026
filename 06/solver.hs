import qualified Data.Map as M
import qualified Data.Set as S
import Data.List.Split (splitOn)
import Text.Printf (printf)
import Data.List (sortOn)

type AdjMap = M.Map Int [Int]
type Pos = (Int, Int)
type KnwonPos = (Int, Pos)
type PossiblePoss = (Int, [Pos])

main :: IO ()
main = do
  contents <- fmap lines getContents
  let adjMap = foldl addLine M.empty contents
  let corners = findCorners adjMap
  let center = findCenter adjMap (S.fromList corners) (S.fromList corners)
  let squareSize = (dist adjMap (corners !! 0) center) -- square size is dist from corner to center + 1
  printf "center: %d, size: %d\n" center squareSize

  -- 1145 is top left, after adding it as anoither anchor it works. but the code is not complete yer
  let knownPoss = [(1, (47,30)), (2, (29,59)), (3, (56,35)), (1154, (20,26))]
  print $ findPossiblePoss adjMap knownPoss 2026
  let possibleCornerPoss = map (\cornerId -> (cornerId, findPossiblePoss adjMap knownPoss cornerId)) corners
  let sortedPossibleCornerPoss = sortOn topLeftToBotRight possibleCornerPoss

  let tlps =snd $ sortedPossibleCornerPoss !! 0
  let validCombos = filter (\c -> isValidSquare squareSize c) [(tlp,trp,blp,brp) 
        | tlp <- (snd $ sortedPossibleCornerPoss !! 0), trp <- (snd $ sortedPossibleCornerPoss !! 1), blp <- (snd $ sortedPossibleCornerPoss !! 2), brp <- (snd $ sortedPossibleCornerPoss !! 3)]
  sequence_ $ [print c | c <- sortedPossibleCornerPoss]
  print validCombos

isValidSquare :: Int -> (Pos, Pos, Pos, Pos) -> Bool
isValidSquare ss ((tlx,tly), (trx,try), (blx,bly), (brx,bry)) = 
  tlx == trx && tly == try + ss  
  -- tly == bly && tlx == blx + ss &&
  -- tlx == brx + ss &&  tly == bry + ss



topLeftToBotRight :: (Int, [Pos]) -> Int
topLeftToBotRight (_, poss) = do
  let n = length poss
  let xAvg = (sum $ map fst poss) `div` n
  let yAvg = (sum $ map snd poss) `div` n
  (xAvg * yAvg)


findPossiblePoss :: AdjMap -> [KnwonPos] -> Int -> [Pos]
findPossiblePoss adjMap knownPoss id = do
  let knwonPossDists = map (\(id2, pos) -> (pos, dist adjMap id id2)) knownPoss
  bruteForceSol knwonPossDists

bruteForceSol :: [(Pos, Int)] -> [Pos]
bruteForceSol possDists = do
  let options = [(x,y) | x <- [0..100], y <- [0..100]]
  filter (\p -> isConsistent p possDists) options

isConsistent :: Pos -> [(Pos, Int)] -> Bool
isConsistent pos possDists = all (eqDist pos) possDists

eqDist :: Pos -> (Pos, Int) -> Bool
eqDist (x1, y1) ((x2, y2), d) = do
  let dx = abs (x1 - x2)
  let dy = abs (y1 - y2)
  (dx+dy) == d

dist :: AdjMap -> Int -> Int -> Int
dist adjMap a b = dist' adjMap b (S.singleton a) (S.singleton a) 0

dist' :: AdjMap -> Int -> S.Set Int -> S.Set Int -> Int -> Int
dist' adjMap target frontier visited d
  | target `S.member` frontier = d
  | otherwise = do
    let nextFrontier = S.fromList $ filter (\n -> n `S.notMember` visited) $ concatMap (getSuccs adjMap) (S.toList frontier)
    let visited' = S.union visited nextFrontier
    dist' adjMap target nextFrontier visited' (d+1)

findCenter :: AdjMap -> S.Set Int -> S.Set Int -> Int
findCenter adjMap frontier visited
  | S.size frontier == 1 = head $ S.toList frontier -- center reached yeeeah
  | otherwise = do
    let nextFrontier = S.fromList $ filter (\n -> n `S.notMember` visited) $ concatMap (getSuccs adjMap) (S.toList frontier)
    let visited' = S.union visited nextFrontier
    findCenter adjMap nextFrontier visited'

getSuccs :: AdjMap -> Int -> [Int]
getSuccs adjMap k = M.findWithDefault [] k adjMap

findCorners :: AdjMap -> [Int]
findCorners adjMap = map fst $ filter (\(f,ts) -> length ts == 2) $ M.toList adjMap

addLine :: AdjMap -> String -> AdjMap
addLine adjMap str = do
  let [from, tos] = splitOn "-" str
  let fromId = read from
  let toIds = map read $ splitOn "," tos
  foldl (addUndirected fromId) adjMap toIds

addUndirected :: Int -> AdjMap -> Int -> AdjMap
addUndirected fromId adjMap toId = do
  let fromSuccs = toId : M.findWithDefault [] fromId adjMap
  let toSuccs = fromId : M.findWithDefault [] toId adjMap
  M.insert toId toSuccs $ M.insert fromId fromSuccs adjMap
