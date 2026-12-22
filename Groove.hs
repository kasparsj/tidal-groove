module Groove where
import Sound.Tidal.Context
import qualified Data.List as L
import Control.Monad (unless)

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

assembleScoreG :: Time -> [Either String row] -> [Phrase row -> ControlPattern]
  -> IO (Phrase row, [Phrase row -> ControlPattern])
assembleScoreG width sections voices = do
  rows <- mapM (either fail pure) sections
  return (Phrase width rows, voices)

-- Generate passive GHCi definitions from a section-first score sheet.
-- Transport commands, live edits and other paragraphs are left unevaluated.
-- The caller supplies the typed row parser and names for the resulting bindings.
authoredScoreG :: [String] -> Int -> Int -> String -> (String,String) -> (String,String) -> String -> IO String
authoredScoreG names count width rowParser (scoreBinding,voiceBinding) (sectionPrefix,instrumentPrefix) source = do
  unless (not (null names) && L.nub names == names && count > 0 && width > 0)
    (fail "Expected distinct section names, positive instrument count and section width")
  let authored = map (dropWhile (L.isPrefixOf "--")) (paragraphsG (lines source))
      expressions prefix = [(rest,body) | header:body <- authored, Just rest <- [L.stripPrefix prefix header]]
      sections = expressions sectionPrefix
      instruments = expressions instrumentPrefix
  sectionDefs <- mapM (parseHeader "section") sections
  voiceDefs <- mapM (parseHeader "instrument") instruments
  unless (map fst sectionDefs == names && map fst voiceDefs == [1..count])
    (fail "Expected named sections and numbered instruments in order")
  let definitions prefix constructor cells = concat
        [tidalBlocks (("let " ++ prefix ++ show i ++ " = " ++ constructor arg ++ rest):map ("    " ++) body)
          | (i,(arg,(rest,body))) <- zip [1 :: Int ..] cells]
      refs prefix n = "[" ++ L.intercalate "," [prefix++show i | i <- [1..n]] ++ "]"
  return (unlines (definitions (scoreBinding ++ "Section") (\name -> rowParser ++ " " ++ show name) sectionDefs
                ++ definitions (voiceBinding ++ "Instrument") (const "id") voiceDefs
                ++ ["(" ++ scoreBinding ++ "," ++ voiceBinding ++ ") <- assembleScoreG "
                    ++ show width ++ " " ++ refs (scoreBinding ++ "Section") (length names) ++ " " ++ refs (voiceBinding ++ "Instrument") count]))
  where
    parseHeader :: Read a => String -> (String,[String]) -> IO (a,(String,[String]))
    parseHeader kind (header,body) = case reads header of
      [(key,rest)] -> return (key,(rest,body))
      _ -> fail ("Invalid " ++ kind ++ " header: " ++ header)

authoredPlacementsG :: [String] -> String -> String -> IO String
authoredPlacementsG names binding source = do
  let authored = map (dropWhile (L.isPrefixOf "--")) (paragraphsG (lines source))
      expressions = [(rest,body) | header:body <- authored, Just rest <- [L.stripPrefix "section " header]]
  parsed <- mapM parse expressions
  unless (not (null names) && names == L.nub names && map fst parsed == names)
    (fail "Expected all distinct parent sections in order")
  return (unlines (concat [tidalBlocks (("let " ++ binding ++ show i ++ " = (" ++ show name ++ ", " ++ rest):map ("    " ++) body ++ ["      )"]) |
                           (i,(name,(rest,body))) <- zip [1 :: Int ..] parsed] ++
    ["let " ++ binding ++ " = [" ++ L.intercalate "," [binding ++ show i | i <- [1..length parsed]] ++ "]"]))
  where
    parse (header,body) = case reads header :: [(String,String)] of
      [(key,rest)] -> return (key,(rest,body))
      _ -> fail ("Invalid parent section header: " ++ header)
