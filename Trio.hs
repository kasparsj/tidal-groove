{-# LANGUAGE OverloadedStrings #-}
-- A complete independent two-section, three-instrument composition.
import qualified Performance as P
import Groove (Phrase(..), lane, authoredScoreG)
import Sound.Tidal.Context
import Control.Concurrent (readMVar)
import Control.Exception (try, SomeException)
import Control.Monad (unless, void)
import qualified Data.List as L
import qualified Data.Map.Strict as M

type Row = (String, [Pattern String])

row :: String -> [Pattern String] -> Either String Row
row name cells
  | length cells == 3 = Right (name,cells)
  | otherwise = Left "Expected three parts"

sheet :: Phrase Row
sheet = Phrase 4 [("A",["bd","cp","hh"]),("B",["bd*2","~","hh*4"])]

voices :: [Phrase Row -> ControlPattern]
voices = [\score -> s (lane score ((!! i) . snd)) | i <- [0..2]]

-- An instrument can inspect another section before rendering its own.
-- A malformed edit to A must therefore be caught even if it breaks B.
crossSectionVoice :: Phrase Row -> ControlPattern
crossSectionVoice score@(Phrase _ rows) = Pattern render Nothing Nothing
  where
    bad = length (queryArc (head (snd (head rows))) (Arc 0 1)) > 1
    render state
      | bad && start (arc state) < 7 && stop (arc state) > 6 =
          error "A's new pattern breaks B"
      | otherwise = query ((voices !! 2) score) state

assert :: String -> Bool -> IO ()
assert msg ok = unless ok (error msg)

reject :: IO () -> IO ()
reject action = do
  result <- try action :: IO (Either SomeException ())
  assert "malformed edit rejected" (either (const True) (const False) result)

main :: IO ()
main = do
  let source = unlines
        [ "setcps 1", "", "-- First section", "section \"A\" [\"bd\",\"cp\",\"hh\"]", ""
        , "section \"B\"", "  [\"bd*2\",\"~\",\"hh*4\"]", ""
        , "instrument 1 $ \\score -> s (lane score ((!! 0) . snd))", ""
        , "instrument 2", "  $ \\score -> s (lane score ((!! 1) . snd))", ""
        , "instrument 3 $ \\score -> s (lane score ((!! 2) . snd))", "", "resetCycles"
        ]
      compile = authoredScoreG ["A","B"] 3 4 "row" ("sheet","voices")
  generated <- compile source
  assert "passive parser compiles two rows and three voices"
    (all (`L.isInfixOf` generated) ["row \"A\"", "row \"B\"", "[writtenSection1,writtenSection2]", "[writtenInstrument1,writtenInstrument2,writtenInstrument3]"]
      && all (not . (`L.isInfixOf` generated)) ["setcps","resetCycles"])
  reject (void (authoredScoreG ["B","A"] 3 4 "row" ("sheet","voices") source))
  reject (void (authoredScoreG ["A","B"] 2 4 "row" ("sheet","voices") source))
  tidal <- startStream defaultConfig{cCtrlListen=False,cEnableLink=False,cVerbose=False} []
  let spec = P.ScoreSpec fst row (map s . snd) [0]
      render = P.renderPhrase voices
  trio <- P.newComposition tidal spec sheet voices render (const (return ()))
  let section = P.section trio
      instrument = P.instrument trio
      loopSection = P.loopSection trio
      returnToScore = P.returnToScore trio
      tracks = readMVar (sPMapMV tidal)
      d2 = streamReplace tidal "2"
      d16 = streamReplace tidal "16"
      hits t i = do
        live <- tracks
        return (maybe 0 (length . P.onsetsG M.empty t . psPattern) (M.lookup i live))
      expect msg t expected = mapM (hits t) ["1","2","3"] >>= assert msg . (==expected)
  cold <- tracks
  tracker <- readMVar (P.installedG trio)
  assert "passively loaded with no tracks or score claims" (M.null cold && maybe True (const False) tracker)
  section "B" ["bd","sn*3","hh*2"]
  prepared <- tracks
  assert "section prepares silently" (M.null prepared)
  mapM_ (uncurry instrument) (zip [1..] voices)
  expect "complete score A" 0 [1,1,1]
  expect "edited score B" 4 [1,3,2]
  d2 silence
  d16 (s "cp*5")
  section "B" ["bd*3","sn*2","hh*4"]
  expect "native silence survives edit" 4 [3,0,4]
  hits 4 "16" >>= assert "native d16 survives" . (==5)
  loopSection "B"
  expect "loop repeats B" 8 [3,0,4]
  instrument 2 $ \score -> s (lane score ((!! 1) . snd))
  expect "explicit rejoin follows edited loop" 0 [3,2,4]
  reject (section "missing" ["bd","sn","hh"])
  reject (section "A" ["bd"])
  reject (instrument 4 (head voices))
  reject (instrument 2 (const (error "bad instrument")))
  reject (section "A" ["bd","sn",error "bad cell"])
  reject (loopSection "missing")
  expect "rejections preserve loop and ownership" 4 [3,2,4]
  returnToScore
  expect "return to full edited score" 0 [1,1,1]
  expect "edited B retained" 4 [3,2,4]
  P.restoreWritten trio
  expect "original B restored" 4 [2,0,4]
  hits 0 "16" >>= assert "restore leaves native d16" . (==5)
  -- Exercise the cross-section dependency as a live-edited instrument and
  -- as a written instrument hidden behind a native replacement.
  let rejectCrossEdit session = do
        (identityBefore,before) <- P.scoreSnapshotG tidal
        activeBefore <- readMVar (P.installedG session)
        reject (P.section session "A" ["bd*2","cp","hh"])
        activeAfter <- readMVar (P.installedG session)
        (identityAfter,afterEdit) <- P.scoreSnapshotG tidal
        let onsets live = [maybe [] (P.onsetsG M.empty t . psPattern) (M.lookup i live)
                          | t <- [0,6], i <- ["1","2","3"]]
            scoreHits active = case active of
              Just (P.InstalledScore _ _ set) -> length (queryArc (lane (P.scoreG set) (head . snd)) (Arc 0 1))
              Nothing -> 0
        assert "failed cross-section edit preserves score" (scoreHits activeBefore == 1 && scoreHits activeAfter == 1)
        assert "failed cross-section edit preserves playback" (identityBefore == identityAfter && onsets before == onsets afterEdit)
  instrument 3 crossSectionVoice
  rejectCrossEdit trio
  P.hush trio
  let guardedVoices = take 2 voices ++ [crossSectionVoice]
  guarded <- P.newComposition tidal spec sheet guardedVoices (P.renderPhrase guardedVoices) (const (return ()))
  mapM_ (uncurry (P.instrument guarded)) (zip [1..] voices)
  streamReplace tidal "3" silence
  rejectCrossEdit guarded
  P.hush guarded
  after <- tracks
  cleared <- readMVar (P.installedG guarded)
  assert "hush clears tracks and ownership" (M.null after && maybe True (const False) cleared)
  putStrLn "Independent trio: passive load, edits, loop, native takeover, rejoin, restore and hush passed"
