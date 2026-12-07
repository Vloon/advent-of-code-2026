import System.IO
import Data.List

-- Return only the unique elements from the list
unique :: (Eq a) => [a] -> [a]
unique xs = _unique xs []
  where
    _unique [] agg      = reverse agg
    _unique (x:xs) agg
      | x `elem` agg    = _unique xs agg
      | otherwise       = _unique xs (x:agg)

-- Initializes the count with all zeros
init_count :: [a] -> [(a, Int)]
init_count xs = map (\n -> (n,0)) xs

-- Increments the count of xs where it equals y
increment_where :: (Eq a) => [(a, Int)] -> a -> [(a, Int)]
increment_where xs y = _increment_where xs y []
  where 
    _increment_where [] y agg = reverse agg
    _increment_where (x:xs) y agg
      | fst x == y            = _increment_where xs y ((fst x, snd x+1):agg)
      | otherwise             = _increment_where xs y (x:agg)

-- For each element, returns the (element, count) tuple
count :: (Eq a) => [a] -> [(a, Int)]
count xs = _count xs (init_count (unique xs))
  where 
    _count [] agg     = agg
    _count (x:xs) agg = _count xs (increment_where agg x)

-- Python style slice
slice :: Int -> Int -> [a] -> [a]
slice from to xs = take (to - from) (drop from xs)

-- Takes the maximum n
take_max_n :: (Ord b) => [(a,b)] -> Int -> [a]
take_max_n xs n = map (\t -> fst t) (slice 0 n sorted_list)
  where sorted_list = reverse (sortBy (\(_,i) (_,j) -> compare i j) xs)

-- Takes the maximum n
take_min_n :: (Ord b) => [(a,b)] -> Int -> [a]
take_min_n xs n = map (\t -> fst t) (slice 0 n sorted_list)
  where sorted_list = sortBy (\(_,i) (_,j) -> compare i j) xs

main :: IO()
main = do
  handle <- openFile "input.txt" ReadMode
  contents <- hGetContents handle

  let str_ids = words contents
  let ids = map read str_ids :: [Int]

  let ids_count = count ids
  let maxthree = take_max_n ids_count 3
  let minthree = take_min_n ids_count 3
  let maxmult = product maxthree
  let minmult = product minthree

  print maxmult
  print minmult
  hClose handle