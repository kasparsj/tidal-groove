module Groove where
import Sound.Tidal.Context

-- Each field of a row can carry its own payload type.
data Phrase row = Phrase Time [row]
lane :: Phrase row -> (row -> Pattern a) -> Pattern a
lane (Phrase width rows) pick = slow (pure width) $ cat $ map (fast (pure width) . pick) rows

-- Replace one named row without changing its position or the phrase width.
replaceRow :: Eq key => (row -> key) -> key -> row -> Phrase row -> Either String (Phrase row)
replaceRow keyOf key replacement (Phrase width rows)
  | keyOf replacement /= key = Left "Replacement row key does not match"
  | length (filter ((== key) . keyOf) rows) /= 1 = Left "Expected one matching row"
  | otherwise = Right (Phrase width [if keyOf row == key then replacement else row | row <- rows])

setF :: Stream -> String -> Pattern Double -> IO ()
setF = streamSetF
setI :: Stream -> String -> Pattern Int -> IO ()
setI = streamSetI

controlled :: Pattern Double -> Pattern Int -> ControlPattern -> ControlPattern
controlled level pitch p = p # gain level # n (fromIntegral <$> pitch)

-- Match the editor's Evaluate Paragraph operation.
paragraphsG :: [String] -> [[String]]
paragraphsG [] = []
paragraphsG rows =
  let (block, rest) = break (all (`elem` [' ', '\t', '\r'])) rows
  in (if null block then [] else [block]) ++ paragraphsG (drop 1 rest)

tidalBlocks :: [String] -> [String]
tidalBlocks = concatMap (\block -> [":{"] ++ block ++ [":}"]) . paragraphsG
