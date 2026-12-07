import Text.Regex.TDFA ( (=~), AllMatches(getAllMatches), AllTextMatches (getAllTextMatches) )
import qualified Data.Map as M
import qualified Data.Set as S

data Location = At Int Int | From Int Int String | Between String String deriving Show
type LocationEdge = (String, Location)
type Pos = (Int,Int)

main :: IO ()
main = do
  contents <- fmap lines getContents
  let locationEdges = map parseLoationEdge contents
  let locPoss = workoutPosition locationEdges
  print $ locPoss M.! "SHOVEL"
  print $ locPoss M.! "X"

workoutPosition :: [LocationEdge] -> M.Map String Pos
workoutPosition locEdges = do
  let coords = M.fromList [(loc, (a,b)) | (loc, (At a b)) <- locEdges]
  let remainingEdges = filter (\(_, loc) -> case loc of At{} -> False; _ -> True) locEdges
  resolveEdges coords remainingEdges

resolveEdges :: M.Map String Pos -> [LocationEdge] -> M.Map String Pos
resolveEdges coords edges = do
  let resolvable = filter (canResolve coords) edges
  if null resolvable
    then coords
    else do 
      let coords' = foldl resolveEdge coords resolvable
      let remaining = filter (not . (canResolve coords)) edges
      resolveEdges coords' remaining

resolveEdge :: M.Map String Pos -> LocationEdge -> M.Map String Pos
resolveEdge coords (source, (From a b target))
  | target `M.member` coords = do
    let (tx, ty) = coords M.! target
    M.insert source (tx+a, ty+b) coords
  | source `M.member` coords = do 
    let (sx, sy) = coords M.! source
    M.insert target (sx-a, sx-b) coords
resolveEdge coords (source, (Between a b))
  | source `M.notMember` coords = do
    let (ax,ay) = coords M.! a
    let (bx,by) = coords M.! b
    M.insert source ((ax+bx)`div`2,(ay+by)`div`2) coords
  | a `M.notMember` coords = do
    let (sx,sy) = coords M.! source
    let (bx,by) = coords M.! b
    M.insert a (2*sx-bx,2*sy-by) coords
  | b `M.notMember` coords = do
    let (sx,sy) = coords M.! source
    let (ax,ay) = coords M.! a
    M.insert b (2*sx-ax,2*sy-ay) coords


canResolve :: M.Map String Pos -> LocationEdge -> Bool
canResolve coords (source, (From _ _ target)) 
  | source `M.member` coords || target `M.member` coords = True
  | otherwise = False
canResolve coords (source, (Between a b)) = do
  let numMembers = length $ filter (\b -> b) [l `M.member` coords | l <- [source, a, b]]
  numMembers >= 2
    

parseLoationEdge :: String -> LocationEdge
parseLoationEdge str
  | [[_, loc, a, b]] <- str =~ "([A-Z]+) is at (-?[0-9]+),(-?[0-9]+)" 
    = (loc, (At (read a) (read b)))
  | [[_, loc, a, b, other]] <- str =~ "([A-Z]+) is ([+-]?[0-9]+),([+-]?[0-9]+) from ([A-Z]+)"
    = (loc, (From (readSigned a) (readSigned b) other))
  | [[_, loc, a, b]] <- str =~ "([A-Z]+) is between ([A-Z]+) and ([A-Z]+)"
    = (loc, (Between a b))
  | otherwise = error "Cannot match!"

readSigned :: String -> Int
readSigned ('+':ds) = read ds
readSigned s = read s
