import Data.Map as Map
import Data.Function ( (&) )
import Data.List ( sortOn )
import Data.Ord ( Down(..) )

-- prints the product of the n most frequent numbers in a list
main :: IO ()
main
  = print
  $ product
  $ 3
  & mostFrequentElements
  $ frequencyCounterFrom [1, 2, 2, 3, 1, 3, 5, 7, 5]

-- counts the frequency of elements in a list
type FrequencyCounter a = [(a, Int)]

-- creates a frequency counter from a list
frequencyCounterFrom :: (Ord a) => [a] -> FrequencyCounter a
frequencyCounterFrom l
  = l
  & Prelude.map (\x -> (x, 1))
  & fromListWith (+)
  & toList

-- creates a list of the n most frequent elements in a frequency counter
mostFrequentElements :: Int -> FrequencyCounter a -> [a]
mostFrequentElements n fc
  = fc
  & sortOn (Down . snd)
  & Prelude.map fst
  & Prelude.take n
