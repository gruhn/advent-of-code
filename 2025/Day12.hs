module Main (main) where
import Utils (Parser, parseFile)
import Data.Set (Set)
import qualified Data.Set as Set
import Text.Megaparsec (sepEndBy, endBy, some, oneOf, sepBy, try)
import Text.Megaparsec.Char (newline, string, char)
import Text.Megaparsec.Char.Lexer (decimal)
import Control.Monad (guard)

type Shape = Set (Int,Int)

shapeFromGrid :: [String] -> Shape
shapeFromGrid rows = Set.fromList $ do
  (y, row) <- zip [0..] rows
  (x, '#') <- zip [0..] row
  return (x,y)

data Region = Region
  { width :: Int
  , height :: Int
  , shape_quantities :: [Int]
  } deriving Show

parser :: Parser ([Shape], [Region])
parser =
  let
    shape :: Parser Shape
    shape = shapeFromGrid <$> do
      decimal
      string ":\n"
      some (oneOf ".#") `endBy` newline

    region :: Parser Region
    region = do
      width <- decimal
      string "x"
      height <- decimal
      string ": "
      shape_qnt <- decimal `sepBy` char ' '
      return (Region width height shape_qnt)
  in do
    shapes <- try shape `endBy` newline
    regions <- region `sepEndBy` newline
    return (shapes, regions)

main :: IO ()
main = do
  (shapes, regions) <- parseFile parser "input/12.txt"
  let shape_sizes = map Set.size shapes

  putStr "Part 1: "
  print $ length $ do
    region <- regions
    let region_size = region.width * region.height
    let total_shape_sizes = sum $ zipWith (*) region.shape_quantities shape_sizes
    guard $ region_size >= total_shape_sizes
