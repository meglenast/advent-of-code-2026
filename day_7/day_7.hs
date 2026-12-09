import qualified Data.Map.Strict as Map

data Point = Point Int Int deriving (Show)

parseCoords :: String -> Point
parseCoords coords =
  let (xStr, yStr) = break (== ',') coords
      parseInt value = read (if take 1 value == "+" then drop 1 value else value)
  in Point (parseInt xStr) (parseInt (tail yStr))

data PointDefinition
  = Absolute Point
  | Offset Point String
  | Between String String
  deriving (Show)

parsePoint :: String -> (String, PointDefinition)
parsePoint str =
  let wordsList = words str
  in case wordsList of
    [name, "is", "at", coords] -> (name, Absolute (parseCoords coords))
    [name, "is", coords, "from", reference] ->
      (name, Offset (parseCoords coords) reference)
    [name, "is", "between", first, "and", second] ->
      (name, Between first second)


evaluatePoint :: Map.Map String PointDefinition -> PointDefinition -> Point
evaluatePoint _ (Absolute point) = point
evaluatePoint definitions (Offset offset reference) =
  let Point refX refY = evaluateNamedPoint definitions reference
      Point offsetX offsetY = offset
  in Point (refX + offsetX) (refY + offsetY)
evaluatePoint definitions (Between first second) =
  let Point x1 y1 = evaluateNamedPoint definitions first
      Point x2 y2 = evaluateNamedPoint definitions second
  in Point ((x1 + x2) `div` 2) ((y1 + y2) `div` 2)

evaluateNamedPoint :: Map.Map String PointDefinition -> String -> Point
evaluateNamedPoint definitions name =
  evaluatePoint definitions
    (Map.findWithDefault (Absolute (Point 0 0)) name definitions)

evaluateAllPoints :: Map.Map String PointDefinition -> [(String, Point)]
evaluateAllPoints definitions =
  [(name, evaluatePoint definitions definition) | (name, definition) <- Map.toList definitions]

-- Identyfy point named SHOVEL
identifyShovelPoint :: Map.Map String PointDefinition -> Point
identifyShovelPoint definitions = evaluateNamedPoint definitions "SHOVEL"

main :: IO ()
main = do
  input <- lines <$> readFile "input.txt"
  parsedPoints <- mapM (return . parsePoint) input
  let definitions = Map.fromList parsedPoints
      evaluatedPoints = evaluateAllPoints definitions
      shovelPoint = identifyShovelPoint definitions
  print evaluatedPoints
  putStrLn $ "SHOVEL is at: " ++ show shovelPoint