readGrid :: FilePath -> IO [String]
readGrid file_path = fmap lines (readFile file_path)

isHashSymbol :: Char -> Bool
isHashSymbol c = c == '#'

validateCoordinate :: [String] -> Int -> Int -> Bool
validateCoordinate grid row col =
    let numRows = length grid
        numCols = length (head grid)
    in row >= 0 && row < numRows && col >= 0 && col < numCols
    && isHashSymbol ((grid !! row) !! col)

validateSquare :: [String] -> Int -> Int -> Int -> Bool
validateSquare grid row col offset =
    let newRow = row + offset
        newCol = col + offset
    in validateCoordinate grid row col
       && validateCoordinate grid newRow col
       && validateCoordinate grid row newCol
       && validateCoordinate grid newRow newCol

countValidSquares :: [String] -> Int
countValidSquares grid =
    sum
        [ 1
        | row <- [0 .. numRows - 1]
        , col <- [0 .. numCols - 1]
        , offset <- [1 .. min (numRows - row - 1) (numCols - col - 1)]
        , validateSquare grid row col offset
        ]
    where
        numRows = length grid
        numCols = length (head grid)

main :: IO ()
main = do
    grid <- readGrid "input.txt"
    print (countValidSquares grid)