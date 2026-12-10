import Data.List.Split (splitOn)
import qualified Data.Set as S
import qualified Data.Map as M
import Data.List (nub, sortOn)

type Pos = (Int, Int)
type Visited = S.Set Pos
type CompositePos = [Pos]
type QueueEntry = (Int, Int, CompositePos) -- exact cost, lb dist, comPos
type Visited2 = M.Map CompositePos Int  -- cost map of visited, cost is exact + lb
type PrecomputedDists = M.Map Pos Int 


part2 :: Bool
part2 = True

main :: IO ()
main = do
  contents <- fmap lines getContents
  let regions = splitOn [""] contents
  let result = product $ map countInstructions regions
  print result

countInstructions :: [String] -> Int
countInstructions layout = do
  let robotPoss = [(r,c) | (r,row) <- zip [0..] layout, (c,ch) <- zip [0..] row, ch == '@']
  if not part2 
   then do 
    let shelterDists = map (bfsDistToS layout) robotPoss
    sum shelterDists
  else do 
    let sPoss = [(r,c) | (r,row) <- zip [0..] layout, (c,ch) <- zip [0..] row, ch == 'S']
    let precomputedDistsFromS = foldl (\acc p -> distsFromMap layout [p] 1 (M.insert p 0 acc)) M.empty sPoss
    let lbDist = (\comPos -> maximum $ map (\p -> precomputedDistsFromS M.! p) comPos)
    lameAStar layout lbDist (M.singleton robotPoss (lbDist robotPoss)) [(0, lbDist robotPoss, robotPoss)]

distsFromMap :: [String] -> [Pos] -> Int -> PrecomputedDists -> PrecomputedDists
distsFromMap layout [] d m = m
distsFromMap layout frontier d m = do
  let nexts = nub $ filter (\p -> p `M.notMember` m) $ filter (validPos layout) $ concatMap nextPoss frontier
  let m' = foldl (\acc p -> M.insert p d acc) m nexts
  distsFromMap layout nexts (d+1) m'




-- lame bc it uses list instead of min heap 
lameAStar :: [String] -> (CompositePos -> Int) -> Visited2 -> [QueueEntry] -> Int
lameAStar layout lbDist considered queue = do
  let (d, lbd, comPos) = head queue
  if compositeZiel layout comPos
    then d
    else do
      let queue' = tail queue
      let nexts = nextComPoss layout comPos
      -- let considered' = S.union considered (S.fromList nexts)
      let nextEntriesFilteredSorted = sortOn (\(d, lbd, _) -> d+lbd) 
            $ filter (\(d,lb,cp) -> cp `M.notMember` considered || (d+lb) < considered M.! cp )
            $ map (\cp -> (d+1, lbDist cp, cp)) nexts
      let considered' = foldl (\acc (d,lb,cp) -> M.insert cp (d+lb) acc) considered nextEntriesFilteredSorted
      let nextQueue = sortedInsert nextEntriesFilteredSorted queue'
      lameAStar layout lbDist considered' nextQueue

sortedInsert :: [QueueEntry] -> [QueueEntry] -> [QueueEntry]
sortedInsert [] q = q
sortedInsert es [] = es
sortedInsert (e@(ed, elbd, _):es) (q@(qd, qlbd, _):qs)
  | (ed + elbd) < (qd + qlbd) = e : sortedInsert es (q:qs)
  | otherwise = q : sortedInsert (e:es) qs

-- lbDist :: [String] -> CompositePos -> Int -- lower bound dist approx for A*
-- lbDist layout compPos = maximum $ map (bfsDistToS layout) compPos


nextComPoss :: [String] -> CompositePos -> [CompositePos]
nextComPoss layout comPos = [up, down, left, right] where
  up = move layout comPos (\(r,c) -> (r-1,c))
  down = move layout comPos (\(r,c) -> (r+1,c))
  left = move layout comPos (\(r,c) -> (r,c-1))
  right = move layout comPos (\(r,c) -> (r,c+1))

move :: [String] -> CompositePos -> (Pos -> Pos) -> CompositePos
move layout comPos moveF = map (\p -> applyMoveIfValid layout moveF p) comPos

applyMoveIfValid :: [String] -> (Pos -> Pos) -> Pos -> Pos
applyMoveIfValid layout moveF p = do
  let p' = moveF p
  if validPos layout p' then p' else p


compositeZiel :: [String] -> CompositePos -> Bool
compositeZiel layout comPos = all (=='S') [layout !! r !! c | (r,c) <- comPos]

bfsDistToS :: [String] -> Pos -> Int
bfsDistToS layout pos= bfs layout (=='S') (S.singleton pos) [pos] 0

bfs :: [String] -> (Char -> Bool) -> Visited -> [Pos] -> Int -> Int
bfs layout ziel visited frontier steps 
  | (not . null) $ filter (\(r,c) -> ziel (layout !! r !! c)) frontier = steps 
  | otherwise = do
    let nexts = nub $ filter (\p -> p `S.notMember` visited) $ filter (validPos layout) $ concatMap nextPoss frontier
    let visited' = S.union visited (S.fromList nexts)
    bfs layout ziel visited' nexts (steps+1)

validPos :: [String] -> Pos -> Bool
validPos layout (r,c) = r >= 0 && c >= 0 && r < (length layout) && c < (length (head layout)) 
  && layout !! r !! c /= '#'

nextPoss :: Pos -> [Pos]
nextPoss (r,c) = [(r-1,c), (r+1,c), (r,c-1), (r,c+1)]
