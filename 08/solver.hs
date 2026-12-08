import Text.Regex.TDFA ( (=~), AllMatches(getAllMatches), AllTextMatches (getAllTextMatches) )
type Input = (String, Int, Int)

main :: IO ()
main = do
  contents <- fmap lines getContents
  let input@(seed, start, len) = parseInput contents
  let password = findPass input 1
  print password
  let start2 = 100000000000000 + start
  let input2 = (seed, start2, len)
  print $ map (findChar input) [start2-1 .. start2+len-2]


findChar :: Input -> Int -> Char
findChar input@(str,_,_) p
  | length str > p = str !! p
  | otherwise = do
    let step = findStep input p --the step in which this pos appeared
    let totalLen = stepToLength input step
    let stepStartPos = totalLen - step -- the first pos in this step
    let p' = (step-1) + ((step-1) - (p-stepStartPos))
    findChar input p'

-- find step based on pos
findStep :: Input -> Int -> Int
findStep input@(str, _, _) pos = if length str > pos then 0 else do
  let minStep = max 0 (floor (sqrt (fromIntegral pos)) - length str)
  head $ map fst 
    $ dropWhile (\(step, strLen) -> strLen <= pos) 
    $ map (\n -> (n, stepToLength input n))
    $ [minStep ..]

stepToLength :: Input -> Int -> Int
stepToLength (str, _, _) n = length str + ((n*(n+1)) `div` 2)


findPass :: Input -> Int -> String
findPass (str, start, len) step 
  | length str >= (start+len) = take len $ drop (start-1) str
  | otherwise = do
    let suffix = reverse $ take step $ drop (step-1) str
    let newStr = str ++ suffix
    findPass (newStr, start, len) (step+1)


parseInput :: [String] -> Input
parseInput strs = (seed, read start, read len) where
  [[_, seed]] = (strs !! 0) =~ "Seed: ([a-z]+)" 
  [[_, start]] = (strs !! 1) =~ "Password start: ([0-9]+)"
  [[_, len]] = (strs !! 2) =~ "Password length: ([0-9]+)"
