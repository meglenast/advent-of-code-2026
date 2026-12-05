import qualified Data.IntSet as IntSet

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

-- part 2

validateRotatedSquare :: IntSet.IntSet -> Int -> Int -> Int -> Int -> Int -> Int -> Bool
validateRotatedSquare occupiedCellIndexes numRows numCols row col rowOffset colOffset =
    isHashPosition (row - colOffset, col + rowOffset)
    && isHashPosition (row + rowOffset - colOffset, col + colOffset + rowOffset)
    where
        isHashPosition (r, c) =
            r >= 0 && r < numRows
            && c >= 0 && c < numCols
           && IntSet.member (r * numCols + c) occupiedCellIndexes

countValidRotatedSquares :: [String] -> Int
countValidRotatedSquares [] = 0
countValidRotatedSquares grid
   | numCols == 0 = 0
   | otherwise =
       sum
           [ countPair start edge
           | start <- occupiedCellIndexes
           , edge <- occupiedCellIndexes
           ]
   where
       numRows = length grid
       numCols = length (head grid)
       occupiedCellIndexes =
           [ index
           | (index, cell) <- zip [0 ..] (concat grid)
           , isHashSymbol cell
           ]
       occupiedCellIndexSet = IntSet.fromList occupiedCellIndexes

       countPair start edge
           | start == edge = 0
           | start > edge = 0
           | start > nextCorner1 = 0
           | start > nextCorner2 = 0
           | not (validateRotatedSquare occupiedCellIndexSet numRows numCols row col rowOffset colOffset) = 0
           | otherwise = 1
           where
               (row, col) = start `divMod` numCols
               (edgeRow, edgeCol) = edge `divMod` numCols
               rowOffset = edgeRow - row
               colOffset = edgeCol - col
               nextCorner1 = (row - colOffset) * numCols + col + rowOffset
               nextCorner2 = (row + rowOffset - colOffset) * numCols + col + colOffset + rowOffset

main :: IO ()
main = do
    grid <- readGrid "input.txt"
    print (countValidRotatedSquares grid)
