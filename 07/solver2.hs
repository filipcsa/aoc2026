import Text.Regex.TDFA ( (=~), AllMatches(getAllMatches), AllTextMatches (getAllTextMatches) )
import qualified Data.Map as M
import qualified Data.Set as S
import Data.List (elemIndex)
import Data.Maybe (fromJust)

data Location = At Int Int | From Int Int String | Between String String deriving Show
type LocationEdge = (String, Location)
type Pos = (Int,Int)

main :: IO ()
main = do
  contents <- fmap lines getContents
  let locationEdges = map parseLoationEdge contents
  let locationIds = extractAllLocationIds locationEdges
  let matrix = buildMatrixForGEM locationIds locationEdges
  print locationIds
  -- sequence_ [print row | row <- matrix]
  let matrix' = gem locationIds matrix
  print $ length locationIds
  print $ length matrix
  -- sequence_ [print row | row <- matrix']
  let xColIdx = fromJust $ elemIndex "X" locationIds
  let answerRow = filter (\r -> (r !! xColIdx) == 1) matrix'
  print answerRow 

gem :: [String] -> [[Float]] -> [[Float]]
gem cols matrix = foldl reduceCol matrix [0..length cols - 1]

reduceCol :: [[Float]] -> Int -> [[Float]]
reduceCol matrix col = do
  let rowIdx = findRowForGem matrix col -- fst row in matrix with all 0s until col which is non 0
  case rowIdx of
    Nothing -> matrix
    (Just idx) -> do
      let divisor = matrix !! idx !! col
      let newRow = [ c / divisor | c <- matrix !! idx]
      [ if rIdx == idx then newRow else adjustRow row newRow col | (rIdx, row) <- zip [0..] matrix]

adjustRow :: [Float] -> [Float] -> Int -> [Float]
adjustRow rowToAdjust pivotRow col = do
  let multiplier = rowToAdjust !! col
  [cToAdjust - pivotC*multiplier | (cToAdjust, pivotC) <- zip rowToAdjust pivotRow]

findRowForGem :: [[Float]] -> Int -> Maybe Int
findRowForGem matrix col = do
  let rowsForGem = map fst $ filter (\(idx, row) -> zerosUntilCol col row) $ zip [0..] matrix
  if null rowsForGem then Nothing else Just $ head rowsForGem

zerosUntilCol :: Int -> [Float] -> Bool
zerosUntilCol 0 (f:fs) = (abs f) > 0.001
zerosUntilCol c (f:fs) = (abs f) < 0.0001 && zerosUntilCol (c-1) fs 


buildMatrixForGEM :: [String] -> [LocationEdge] -> [[Float]]
buildMatrixForGEM locIds edges = map (buildMatrixRow locIds) edges

buildMatrixRow :: [String] -> LocationEdge -> [Float]
buildMatrixRow locIds (source, At a b) = do
  let leftHandPart = [ if locId == source then 1.0 else 0.0 | locId <- locIds ] :: [Float]
  let rightHandPart = map fromIntegral [a,b]
  leftHandPart ++ rightHandPart
buildMatrixRow locIds (source, From a b other) = do
  let leftHandPart = [ if locId == source then 1.0 else if locId == other then -1.0 else 0 | locId <- locIds ] :: [Float]
  let rightHandPart = map fromIntegral [a,b]
  leftHandPart ++ rightHandPart
buildMatrixRow locIds (source, Between a b ) = do
  let leftHandPart = [ if locId == source then 2.0 else if locId == a || locId == b then -1.0 else 0 | locId <- locIds ] :: [Float]
  leftHandPart ++ [0.0, 0.0]


extractAllLocationIds :: [LocationEdge] -> [String]
extractAllLocationIds locationEdges = S.toList $ foldl extractLocationIds S.empty locationEdges

extractLocationIds :: S.Set String -> LocationEdge -> S.Set String
extractLocationIds set (source, At _ _) = S.insert source set 
extractLocationIds set (source, From _ _ other) = S.insert other $ S.insert source set 
extractLocationIds set (source, Between a b) = S.insert b $ S.insert a $ S.insert source set 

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
