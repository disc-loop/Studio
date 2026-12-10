import Data.Map as Map
import Data.Maybe as Maybe
import Data.Function ( (&) )
import Data.List ( sortOn )
import Data.Ord ( Down(..) )

main :: IO ()
main
  = putStrLn
  $ show
  $ head [1, 2, 2, 3, 1, 3, 5, 7, 5]

frequencyCounterFrom :: (Ord a) => [a] -> [(a, Int)]
frequencyCounterFrom l
  = l
  & Prelude.map (\x -> (x, 1))
  & fromListWith (+)
  & toList
