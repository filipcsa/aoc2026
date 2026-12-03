type Pos = (Int, Int)

main :: IO ()
main = do
  contents <- fmap lines getContents
  let layout = contents :: [[Char]]
  print $ countSquares layout

countSquares :: [[Char]] -> Int
countSquares layout = do
  let (h,w) = (length layout, length $ head layout)
  sum $ [countSquaresAt layout h w (r,c) | r <- [0..h-1], c <- [0..w-1]]

countSquaresAt :: [[Char]] -> Int -> Int -> Pos -> Int
countSquaresAt layout h w pos@(r,c)
  | layout !! r !! c == '.' = 0
  | r == h-1 || c == w-1 = 0
  | otherwise = do
    -- we always start from top left and only consider 'upwards' positive rotations
    -- no need to consider downward rotations since they will be caught as upwards rotations of different squares
    let maxRowDelta = r
    let maxColDelta = (w-1-c)
    let deltas = [(rd,cd) | rd <- [0..maxRowDelta], cd <- [1..maxColDelta]] -- deltas are not guaranteed to be within the layout, the max delta above is just some simple refusal of clear outsiders
    sum $ map (\b -> if b then 1 else 0) $ [isSquare layout pos delta | delta <- deltas]

isSquare :: [[Char]] -> Pos -> Pos -> Bool
isSquare layout (r,c) (rd,cd) = 
  isTree layout (r,c) && -- top left
  isTree layout (r-rd,c+cd) && -- top right
  isTree layout (r+cd,c+rd) && -- bottom left 
  isTree layout (r-rd+cd,c+cd+rd) -- bottom right (shifted from top left)

isTree :: [[Char]] -> (Int, Int) -> Bool
isTree layout (r,c) = r >= 0 && r < length layout && c >= 0 && c < length (head layout) 
  && layout !! r !! c == '#'

-- PART 1
-- countSquares :: [[Char]] -> Int
-- countSquares layout = do
--   let (h,w) = (length layout, length $ head layout)
--   sum $ [countSquaresAt layout h w (r,c) | r <- [0..h-1], c <- [0..w-1]]

-- countSquaresAt :: [[Char]] -> Int -> Int -> Pos -> Int
-- countSquaresAt layout h w pos@(r,c)
--   | layout !! r !! c == '.' = 0
--   | r == h-1 || c == w-1 = 0
--   | otherwise = do
--     let maxSquareSize = min (h - 1 - r) (w - 1 - c)
--     sum $ map (\b -> if b then 1 else 0) $ [isSquare layout pos squareSize | squareSize <- [1 .. maxSquareSize]]

-- isSquare :: [[Char]] -> Pos -> Int -> Bool
-- isSquare layout (r,c) ss = isTree layout (r,c) && isTree layout (r+ss,c) && isTree layout (r+ss,c+ss) && isTree layout (r,c+ss) 