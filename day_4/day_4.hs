import Data.Char (isSpace)

readBarcodes :: FilePath -> IO [String]
readBarcodes filePath = fmap lines (Prelude.readFile filePath)

readBarcodeAsString :: FilePath -> IO String
readBarcodeAsString filePath = (filter (not . isSpace) <$> Prelude.readFile filePath)

minimumInstructions :: String -> Int
minimumInstructions [] = 0
minimumInstructions barcode =
    head
        [ period
        | period <- [1 .. length barcode]
        , all (compatiblePeriod period) [0 .. period - 1]
        ]
  where
    compatiblePeriod period residue =
        knownColorsAgree
            [ color
            | (position, color) <- zip [0 ..] barcode
            , position `mod` period == residue
            , color /= '?'
            ]

    knownColorsAgree [] = True
    knownColorsAgree (firstColor : otherColors) =
        all (== firstColor) otherColors

main :: IO ()
main = do
    barcodes <- readBarcodes "input.txt"
    mergedBarcode <- readBarcodeAsString "input.txt"
    putStrLn ("Part 1: " ++ show (sum (map minimumInstructions barcodes)))
    putStrLn ("Part 2: " ++ show (minimumInstructions mergedBarcode))
