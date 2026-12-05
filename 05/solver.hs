import Text.Regex.TDFA ( (=~), AllMatches(getAllMatches), AllTextMatches (getAllTextMatches) )
import Data.List.Split (splitOn)
import qualified Data.Set as S
import Data.List (nub)
import Numeric (showOct)

data Button = I Int | Mult Int | Div Int | Chg Int Int | Oct | Bksp deriving Show


main :: IO ()
main = do
  contents <- fmap (head . lines) getContents
  let buttons = map parseButton $ splitOn " " contents
  let combsOf3 = concatMap (\n -> combos n buttons) [1..3]
  let eligibleNums = map (evalButtons 0) combsOf3
  print $ sum $ nub eligibleNums
  let allPossobleNumSet = buildAllSet (S.singleton 0) buttons
  print $ sum $ S.toList allPossobleNumSet

buildAllSet :: S.Set Int -> [Button] -> S.Set Int
buildAllSet set buttons = do
  let nextSet = extendSet set buttons
  if S.size nextSet > S.size set
    then buildAllSet nextSet buttons
    else set

extendSet :: S.Set Int -> [Button] -> S.Set Int
extendSet set buttons = do 
  let nextSet = S.fromList $ concatMap (\n -> extendNum n buttons) set
  S.union set nextSet

extendNum :: Int -> [Button] -> [Int]
extendNum n buttons = filter fourDigit $ map (\b -> evalButtons n [b]) buttons

fourDigit :: Int -> Bool
fourDigit n = length (show n) <= 4

evalButtons :: Int -> [Button] -> Int
evalButtons n [] = n
evalButtons n ((I i):bs) = evalButtons (read $ (show n ++ show i)) bs
evalButtons n ((Mult i):bs) = evalButtons (n * i) bs
evalButtons n ((Div i):bs) = evalButtons (n `div` i) bs
evalButtons n ((Chg a b):bs) = evalButtons (change n a b) bs
evalButtons n ((Oct):bs) = evalButtons (oct n) bs
evalButtons n ((Bksp):bs) = evalButtons (bckp n) bs

bckp :: Int -> Int
bckp a = do
  let aStr = show a
  if length aStr > 1 -- starting with 0
    then read $ take ((length aStr) - 1) aStr
    else 0

oct :: Int -> Int
oct a = read (showOct a "")

change :: Int -> Int -> Int -> Int
change n a b = do
  let nstr = show n
  let aChar = head $ show a
  let bChar = head $ show b
  read $ change' nstr aChar bChar

change' :: String -> Char -> Char -> String
change' [] _ _ = ""
change' (n:ns) a b
  | n == a = b : change' ns a b
  | otherwise = n : change' ns a b


combos :: Int -> [Button] -> [[Button]]
combos 1 choices = map (\c -> [c]) choices
combos n choices = concatMap (\comb -> (map (\c -> c : comb) choices)) combs 
  where combs = combos (n-1) choices

parseButton :: String -> Button
parseButton str
  | str =~ "\\[[0-9]\\]" = I (read $ [str !! 1])
  | str =~ "\\[\\*[0-9]\\]" = Mult (read $ [str !! 2])
  | str =~ "\\[/[0-9]\\]" = Div (read $ [str !! 2])
  | str =~ "\\[[0-9]->[0-9]\\]" = Chg (read $ [str !! 1]) (read $ [str !! 4])
  | str == "[oct]" = Oct
  | str == "[bksp]" = Bksp
  | otherwise = error "Cannot parse!"
