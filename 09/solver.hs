type Pos = (Int, Int)

main :: IO ()
main = do
  contents <- fmap lines getContents
  let layout = fillDeducible contents
  sequence_ [ print row | row <- layout]
  print $ measureTime layout

-- DEDUCING

fillDeducible :: [[Char]] -> [[Char]]
fillDeducible layout = do
  let layout' = sweepAndFill layout
  if layout == layout'
    then layout
    else fillDeducible layout'

sweepAndFill :: [[Char]] -> [[Char]]
sweepAndFill layout = do
  let h = length layout
  let w = length $ head layout
  [[tryToFill layout (r,c) | c <- [0..w-1]] | r <- [0..h-1]]

tryToFill :: [[Char]] -> Pos -> Char
tryToFill layout pos@(r,c)
  | layout !! r !! c /= '.' = layout !! r !! c
  | length options == 1 = head options
  | length strictOptions == 1 = head strictOptions
  | otherwise = '.'
  where 
    options = getFillOptions layout pos
    strictOptions = filter (canFillChar layout pos True) options


getFillOptions :: [[Char]] -> Pos -> [Char]
getFillOptions layout pos = filter (canFillChar layout pos False) "|-F7LJ"

canFillChar :: [[Char]] -> Pos -> Bool -> Char -> Bool
canFillChar layout pos strict '|' = connectsV layout pos strict
canFillChar layout pos strict '-' = connectsH layout pos strict
canFillChar layout pos strict 'F' = connectsF layout pos strict
canFillChar layout pos strict '7' = connects7 layout pos strict
canFillChar layout pos strict 'L' = connectsL layout pos strict
canFillChar layout pos strict 'J' = connectsJ layout pos strict

connectsV :: [[Char]] -> Pos -> Bool -> Bool
connectsV layout pos@(r,c) strict = connectsDown layout (r-1,c) strict && connectsUp layout (r+1,c) strict 

connectsH :: [[Char]] -> Pos -> Bool -> Bool
connectsH layout pos@(r,c) strict = connectsRight layout (r,c-1) strict && connectsLeft layout (r,c+1) strict

connectsF :: [[Char]] -> Pos -> Bool -> Bool
connectsF layout pos@(r,c) strict = connectsUp layout (r+1,c) strict && connectsLeft layout (r,c+1) strict

connects7 :: [[Char]] -> Pos -> Bool -> Bool
connects7 layout pos@(r,c) strict = connectsRight layout (r,c-1) strict && connectsUp layout (r+1,c) strict

connectsL :: [[Char]] -> Pos -> Bool -> Bool
connectsL layout pos@(r,c) strict = connectsDown layout (r-1,c) strict && connectsLeft layout (r,c+1) strict

connectsJ :: [[Char]] -> Pos -> Bool -> Bool
connectsJ layout pos@(r,c) strict = connectsDown layout (r-1,c) strict && connectsRight layout (r,c-1) strict

connectsDown :: [[Char]] -> Pos -> Bool -> Bool
connectsDown layout pos@(r,c) strict
  | offGrid layout pos = False 
  | otherwise = layout !! r !! c `elem` (considerDot strict ['|', 'F', '7']) 

connectsUp :: [[Char]] -> Pos -> Bool -> Bool
connectsUp layout pos@(r,c) strict
  | offGrid layout pos = False 
  | otherwise = layout !! r !! c `elem` (considerDot strict ['|', 'L', 'J'])

connectsLeft :: [[Char]] -> Pos -> Bool -> Bool
connectsLeft layout pos@(r,c) strict
  | offGrid layout pos = False 
  | otherwise = layout !! r !! c `elem` (considerDot strict ['-', '7', 'J'])

connectsRight :: [[Char]] -> Pos -> Bool -> Bool
connectsRight layout pos@(r,c) strict
  | offGrid layout pos = False 
  | otherwise = layout !! r !! c `elem` (considerDot strict ['-', 'F', 'L'])

considerDot :: Bool -> [Char] -> [Char]
considerDot False cs = cs ++ "."
considerDot True cs = cs

offGrid :: [[Char]] -> Pos -> Bool
offGrid layout (r,c) = not $ (r >= 0 && c >= 0 && r < length layout && c < (length $ head layout))


-- TIMING
measureTime :: [[Char]] -> Int
measureTime layout = do
  let h = length layout - 1
  let w = (length $ head layout) - 1
  sum $ concat [[measureTimeFor layout (r,c) | c <- [0..w]] | r <- [0..h]]

measureTimeFor :: [[Char]] -> Pos -> Int
measureTimeFor layout (r,c) = do
  let factor = 1 + r + 1000*c
  factor * charPrice (layout !! r !! c)

charPrice :: Char -> Int
charPrice '|' = 2
charPrice '-' = 3
charPrice 'F' = 5
charPrice '7' = 7
charPrice 'L' = 11
charPrice 'J' = 13
charPrice _ = 0

