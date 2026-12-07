import Text.Regex.TDFA ( (=~), AllMatches(getAllMatches), AllTextMatches (getAllTextMatches) )
import qualified Data.Map as M

data Location = At Int Int | From Int Int String | Between String String deriving Show
type Pos = (Int,Int)

main :: IO ()
main = do
  contents <- fmap lines getContents
  let locations = foldl parseLocation M.empty contents
  let coords = findCoords locations M.empty "SHOVEL"
  print $ coords `myGet` "SHOVEL"
  -- WR is between C and X in my input so need to see C and WR
  let coords' = findCoords locations coords "WR"
  print $ coords' `myGet` "WR"

myGet :: M.Map String v -> String -> v
myGet m k 
  | k `M.member` m = m M.! k
  | otherwise = error k

findCoords :: M.Map String Location -> M.Map String Pos -> String -> M.Map String Pos
findCoords locs coords loc
  | loc `M.member` coords = coords
  | otherwise = case locs `myGet` loc of 
    (At a b) -> M.insert loc (a,b) coords
    (From a b other) -> do
      let coords' = findCoords locs coords other
      let (x,y) = coords' `myGet` other
      let locCoord = (x+a,y+b)
      M.insert loc locCoord coords'
    (Between a b) -> do
      let coords' = findCoords locs coords a
      let coords'' = findCoords locs coords' b
      let (ax,ay) = coords'' `myGet` a
      let (bx,by) = coords'' `myGet` b
      let locCoors = ((ax+bx) `div` 2, (ay+by) `div` 2)
      M.insert loc locCoors coords''
    

parseLocation :: M.Map String Location -> String -> M.Map String Location
parseLocation locs str
  | [[_, loc, a, b]] <- str =~ "([A-Z]+) is at (-?[0-9]+),(-?[0-9]+)" 
    = M.insert loc (At (read a) (read b)) locs
  | [[_, loc, a, b, other]] <- str =~ "([A-Z]+) is ([+-]?[0-9]+),([+-]?[0-9]+) from ([A-Z]+)"
    = M.insert loc (From (readSigned a) (readSigned b) other) locs
  | [[_, loc, a, b]] <- str =~ "([A-Z]+) is between ([A-Z]+) and ([A-Z]+)"
    = M.insert loc (Between a b) locs
  | otherwise = error "Cannot match!"

readSigned :: String -> Int
readSigned ('+':ds) = read ds
readSigned s = read s
