
import Data.List (elemIndex)
import Data.Maybe (fromJust)

readString :: FilePath -> IO String
readString filePath = concat . lines <$> readFile filePath

-- part 1

travelDistanceByPattern :: String -> String -> Int
travelDistanceByPattern _ [] = 0
travelDistanceByPattern wayPoints (headPattern:tailPattern) =
    case elemIndex headPattern wayPoints of
        Nothing -> 0
        Just distance ->
            distance + 1 +
            travelDistanceByPattern
                (drop (distance + 1) wayPoints)
                tailPattern

-- part 2

frequencyMap :: String -> [(Char, Int)]
frequencyMap pattern =
    [(c, length [x | x <- pattern, x == c]) | c <- "roygbv"]

optimalValues :: Char -> String
optimalValues current =
    reverse (tail (take 7 (dropWhile (/= current) (cycle "roygbv"))))

getOptimalColor :: Char -> [(Char, Int)] -> Char
getOptimalColor current frequencies =
    head [c | c <- optimalValues current,
              (color, count) <- frequencies,
              color == c,
              count > 0]

updateFrequencies :: Char -> [(Char, Int)] -> [(Char, Int)]
updateFrequencies next =
    map (\(c, count) -> (c, if c == next then count - 1 else count))

getDistance :: Char -> Char -> Int
distance = case elemIndex next (optimalValues current) of
    Just index -> 6 - index
    Nothing -> 0

optimalDistance :: Char -> [(Char, Int)] -> Int
optimalDistance _ frequencies
    | all (== 0) (map snd frequencies) = 0
optimalDistance current frequencies =
    let next = getOptimalColor current frequencies
        distance = getDistance current next
        updatedFrequencies = updateFrequencies next frequencies
    in distance + optimalDistance next updatedFrequencies

main :: IO ()
main = do
    pattern <- readString "input.txt"
    let part1 = travelDistanceByPattern (drop 1 $ cycle "roygbv") pattern
        part2 = optimalDistance 'r' (frequencyMap pattern)
    putStrLn ("Part 1: " ++ show part1)
    putStrLn ("Part 2: " ++ show part2)
