import Data.Array (accumArray, assocs)
import Data.List (sortOn)

readInts :: FilePath -> IO [Int]
readInts path = do
    fileContent <- readFile path
    return (map read (lines fileContent))

frequencyMap :: [Int] -> [(Int, Int)]
frequencyMap xs = assocs (accumArray (+) 0 (100, 999) [(x, 1) | x <- xs])

sortByDecendingFrequencyMap :: [(Int, Int)] -> [(Int, Int)]
sortByDecendingFrequencyMap xs = sortOn snd xs

filterNonZero :: [(Int, Int)] -> [(Int, Int)]
filterNonZero xs = filter (\(_, count) -> count > 0) xs

takeTopN :: Int -> [(Int, Int)] -> [(Int, Int)]
takeTopN n xs = take n (filterNonZero (sortByDecendingFrequencyMap xs))

productOfTopN :: Int -> [(Int, Int)] -> Int
productOfTopN n xs = product (map fst (takeTopN n xs))

main :: IO ()
main = do
    ints <- readInts "numbers.txt"
    print (productOfTopN 3 (frequencyMap ints))
