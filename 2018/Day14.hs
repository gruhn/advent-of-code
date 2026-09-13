module Main where
import qualified Data.Sequence as Seq
import Data.Sequence (Seq)
import Data.Char (intToDigit)

toDigits :: Int -> [Int]
toDigits num
  | num < 0 = undefined
  | num == 0 = [0]
  | otherwise = go num
  where
    go 0 = []
    go n =
      let (num_rest, digit) = divMod n 10 in
      digit : go num_rest

recipes :: [Int]
recipes =
  let
    go :: (Int, Int, Seq Int) -> [Int]
    go (pos1, pos2, nums) =
      let
        val1 = nums `Seq.index` pos1
        val2 = nums `Seq.index` pos2

        new_digits = reverse $ toDigits $ val1 + val2
        new_nums = nums Seq.>< Seq.fromList new_digits

        new_pos1 = (pos1 + val1 + 1) `mod` Seq.length new_nums
        new_pos2 = (pos2 + val2 + 1) `mod` Seq.length new_nums
      in
        new_digits ++ go (new_pos1, new_pos2, new_nums)

    initial_digits :: [Int]
    initial_digits = [3,7]
  in
    initial_digits ++ go (0, 1, Seq.fromList initial_digits)

infixIndex :: Eq a => [a] -> [a] -> Maybe Int
infixIndex inf list = go 0 inf list
  where
    go i [] _ = Just (i - length inf)
    go _ (_:_) [] = Nothing
    go i (a:as) (b:bs)
      | a == b    = go (i+1) as bs
      | otherwise = go (i+1) inf bs

main :: IO ()
main = do
  putStr "Part 1: "
  putStrLn
    $ map intToDigit
    $ take 10
    $ drop 380621 recipes

  putStr "Part 2: "
  print $ infixIndex [3,8,0,6,2,1] recipes
