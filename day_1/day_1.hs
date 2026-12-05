import Data.Array (accumArray, assocs)
import Data.List (sortOn)

readInts :: FilePath -> IO [Int]
readInts path = do
    fileContent <- readFile path
    return (map read (lines fileContent))

frequencyMap :: [Int] -> [(Int, Int)]
frequencyMap xs = assocs (accumArray (+) 0 (100, 999) [(x, 1) | x <- xs])

sortFrequencyMap :: [(Int, Int)] -> [(Int, Int)]
sortFrequencyMap xs = reverse (sortOn snd xs)

takeTopN :: Int -> [(Int, Int)] -> [(Int, Int)]
takeTopN n xs = take n (sortFrequencyMap xs)

productOfTopN :: Int -> [(Int, Int)] -> Int
productOfTopN n xs = product (map fst (takeTopN n xs))

main :: IO ()
main = do
    ints <- readInts "numbers.txt"
    print (productOfTopN 3 (frequencyMap ints))
