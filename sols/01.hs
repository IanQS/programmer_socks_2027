
import qualified Data.HashMap.Strict as HashMap
import           Data.Heap           (MaxHeap, MaxPrioHeap)
import qualified Data.Heap           as H
import           Data.List           (sortBy)
import           Data.Ord            (comparing)
import           Lib


main :: IO ()
main = do
  itemIDs' <- readFile "data_inputs/01_1.txt"
  let itemIDs = map (\x -> read x :: Int) $ lines itemIDs'

  let count = HashMap.toList $ HashMap.fromListWith (+) [(item, 1) | item <- itemIDs]
  let sorted = sortBy (comparing snd ) count
  let top3 = take 3 $ sorted
  let multRes = foldr (\x y -> fst x * y) 1 top3

  putStrLn $ show multRes

  pure () --"done"
