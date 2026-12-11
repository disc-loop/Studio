import System.Environment (getArgs)
import Data.Map as Map
import Data.Function ( (&) )
import Data.List ( sortOn )
import Data.Ord ( Down(..) )

-- prints the product of the n most frequent numbers in a list
main :: IO ()
main = do
  args <- getArgs
  n <- read $ head args
  -- read in value for ls
  print $ product $ n `mostFrequentElements` ls

-- TODO: reads the value for n from the program args

-- TODO: reads the value of the list from a file

-- counts the frequency of elements in a list
type FrequencyCounter a = [(a, Int)]

-- creates a frequency counter from a list
frequencyCounterFrom :: (Ord a) => [a] -> FrequencyCounter a
frequencyCounterFrom l
  = l
  & Prelude.map (\x -> (x, 1))
  & fromListWith (+)
  & toList

-- creates a list of the n most frequent elements in a list
mostFrequentElements :: Int -> (Ord a) => [a] -> [a]
mostFrequentElements n ls
  = frequencyCounterFrom ls
  & sortOn (Down . snd)
  & Prelude.map fst
  & Prelude.take n
