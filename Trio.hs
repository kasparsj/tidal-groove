{-# LANGUAGE OverloadedStrings #-}
-- A complete independent two-section, three-instrument composition.
import qualified Performance as P
import Groove (Phrase(..), lane)
import qualified Runtime as R
import ScoreLoader (checkedRowG, scoreScriptG)
import Variation (VoicePolicy(..))
import Sound.Tidal.Context
import Control.Concurrent (readMVar)
import Control.Exception (try, SomeException, bracket)
import Control.Monad (unless, void)
import qualified Data.List as L
import qualified Data.Map.Strict as M
import qualified System.Directory as D
import System.Environment (getEnv,setEnv)
import System.FilePath ((</>))
import System.Posix.Temp (mkdtemp)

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
  oldHome <- getEnv "HOME"
  tmp <- D.getTemporaryDirectory >>= D.canonicalizePath
  bracket (mkdtemp (tmp </> "trio-score-XXXXXX")) D.removeDirectoryRecursive $ \home ->
    bracket (setEnv "HOME" home) (const (setEnv "HOME" oldHome)) $ \_ -> runTests

runTests :: IO ()
runTests = do
  let source = unlines
        [ "movement \"trio\" \"Trio\" 0 4 fst row raw", "", "setcps 1", "", "-- First section"
        , "inMovement trio $ section \"A\" [\"bd\",\"hh\",\"cp\"]", ""
        , "inMovement trio $", "  section \"B\"", "    [\"bd*2\",\"hh*4\",\"~\"]", ""
        , "inMovement trio $ instrument 1 $ \\score -> s (lane score ((!! 0) . snd))", ""
        , "inMovement trio $", "  instrument 2", "    $ \\score -> s (lane score ((!! 1) . snd))", ""
        , "inMovement trio $ instrument 3 $ \\score -> s (lane score ((!! 2) . snd))", "", "resetCycles" ]
      parentDecls = unlines ["let fst = Prelude.fst","    row name cells = Right (name,cells)","    raw = map s . snd", ""
        , "compositionPolicy \"Trio\" [\"Beat\",\"Hat\",\"Clap\"] voices defaultPolicyG plainFinishG firstFollowG", ""]
      parent = parentDecls ++ "section \"Trio\" (at 0 trio)"
      compile generation p src = scoreScriptG generation [] p [("01-trio.tidal",src)]
      good = either error id (compile 1 parent source)
      bad p src = either (const True) (const False) (compile 1 p src)
  assert "passive parser compiles two rows and three voices"
    (all (`L.isInfixOf` good) ["scoreCandidate1_row0_1", "scoreCandidate1_row0_2", "scoreCandidate1_voice0_1","scoreCandidate1_voice0_3"] &&
      all (not . (`L.isInfixOf` good)) ["setcps","resetCycles"])
  assert "fresh candidate definitions" ("scoreCandidate2_row0_1" `L.isInfixOf` either error id (compile 2 parent source))
  assert "boot and native vocabulary cannot be replaced by score declarations"
    (all (\name -> bad (parent++"\n\nlet "++name++" = ()") source)
      ["bootWorkspace","loadScript","xfade","jumpIn'","nudgeAll","silence","s","fast","within","gain","note","stack","lane","d16"])
  assert "mismatched section labels cannot enter the written score"
    (case checkedRowG fst (\n cs -> Right ("other "++n, cs)) "A" ([] :: [Int]) of
       Left _ -> "Loader.checkedRowG" `L.isInfixOf` good
       Right _ -> False)
  assert "shared record selector names rejected before publication"
    (bad (parent++"\n\ndata Shared = One {val :: Int} | Two {val :: Int}") source)
  assert "misspelled section scopes cannot silently shorten a movement"
    (all (\prefix -> bad parent (source++"\n"++prefix++"section \"C\" [\"bd\"]\n"))
      ["inMovemnt trio $ ", "within trio $\n  ", "inMovemnt trio\n  "])
  assert "helper arguments may use command names"
    (not (bad parent (source++"\nlet doubleName section = section ++ section\n")))
  assert "manual native transforms and quoted command names are not edits"
    (not (bad parent (source++"\nd1 $ within (0,1) (fast 2) $ s \"section instrument\"\n")))
  assert "wrong lexical target" (bad parent (source ++ "\ninMovement other $ section \"C\" [\"bd\"]\n"))
  assert "duplicate section" (bad parent (source ++ "\ninMovement trio $ section \"B\" [\"bd\"]\n"))
  assert "missing/duplicate/malformed parent sections" (all (\p -> bad p source)
    [parentDecls, parent++"\n\nsection \"Trio\" (at 0 trio)", parent++"\n\n  section", parentDecls++"section \"Trio\" (at 0 other)"])
  let source2 = unlines
        [ "movement \"other\" \"Other\" 127 4 fst row raw", ""
        , "inMovement other $ section \"A\" [\"bd\",\"hh\",\"cp\"]", ""
        , "inMovement other $ instrument 1 $ \\sc -> s (lane sc ((!! 0) . snd))", ""
        , "inMovement other $ instrument 2 $ \\sc -> s (lane sc ((!! 1) . snd))", ""
        , "inMovement other $ instrument 3 $ \\sc -> s (lane sc ((!! 2) . snd))"]
      firstPlace = "section \"Trio\" (at 0 trio)"
      secondPlace = "section \"Other\" (at 8 other)"
      placements a b = parentDecls ++ a ++ "\n\n" ++ b
      two p = scoreScriptG 3 [] p [("01-trio.tidal",source),("02-other.tidal",source2)]
      rejected = either (const True) (const False)
  assert "overlapping names and lanes are independent" (not (rejected (two (placements firstPlace secondPlace))))
  assert "numbered-order parent coverage enforced" (rejected (two (placements secondPlace firstPlace)))
  assert "parent cannot omit second movement" (rejected (two (parentDecls++firstPlace)))
  assert "parent cannot reference wrong child" (rejected (two (placements firstPlace "section \"Other\" (at 8 trio)")))
  assert "stale names cannot resolve to old interactive bindings" ("scoreStaleCandidate3_voices" `L.isInfixOf` either error id (scoreScriptG 3 ["voices"] parent [("01-trio.tidal",source)]))
  assert "reserved native binding rejected" (bad (parentDecls++"\nlet d2 = silence\n\n"++firstPlace) source)
  assert "reject keyword, contextual name, wildcard and protected publication primitive" (all (\name ->
    bad (parentDecls++"\nlet "++name++" = 1\n\n"++firstPlace) source) ["case","pattern","_","pure"])
  assert "reject hidden top-level semicolon" (bad (parentDecls++"\nlet stagedDecl = (); d2 = True\n\n"++firstPlace) source)
  assert "reject extra binders in outer LHS" (all (\lhs ->
    bad (parentDecls++"\nlet "++lhs++"\n\n"++firstPlace) source)
      ["stagedDecl@(d2, quiet) = (True, False)","x `d2` y = True","x == y = True","stagedDecl, d2 :: Bool"])
  assert "reject unconsumed data/type continuation declaration" (bad (parentDecls++"\ntype Hidden = Int\nd2 = True\n\n"++firstPlace) source)
  assert "reject movement handle in numeric placement argument" (bad (parentDecls++"section \"Trio\" (at trio trio)") source)
  assert "allow ordinary numeric argument expression" (not (bad (parentDecls++"section \"Trio\" (at (1 + 2) trio)") source))
  assert "internal candidate reference rejected" (bad (parentDecls++"\nlet stale = scoreCandidate1_beat\n\n"++firstPlace) source)
  tidal <- startStream defaultConfig{cCtrlListen=False,cEnableLink=False,cVerbose=False} []
  bracket (R.newRuntime tidal) R.stopRuntime (testRuntime tidal)

testRuntime :: Stream -> R.Runtime -> IO ()
testRuntime tidal runtime = do
  let activate movements placements = do
        token <- R.beginCandidate runtime
        R.composition <$> R.activate runtime token movements placements "Trio" ["Beat","Hat","Clap"]
          (VoicePolicy [1,2,3] 1 [2,3] [1,2,3]) R.defaultPolicyG R.plainFinishG R.firstFollowG
      spec = P.ScoreSpec fst row (map s . snd)
      movements = [P.Movement "Trio" 0 spec sheet voices]
  trio <- activate movements [("Trio",P.at 0 0)]
  let section = P.childSection trio 0
      instrument = P.instrument trio 0
      loopSection = P.loopSection trio 0
      returnToScore = P.returnToScore trio 0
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
  P.restoreWritten trio 0
  expect "original B restored" 4 [2,0,4]
  hits 0 "16" >>= assert "restore leaves native d16" . (==5)
  -- Exercise the cross-section dependency as a live-edited instrument and
  -- as a written instrument hidden behind a native replacement.
  let rejectCrossEdit session = do
        (identityBefore,before) <- P.scoreSnapshotG tidal
        activeBefore <- readMVar (P.installedG session)
        reject (P.childSection session 0 "A" ["bd*2","cp","hh"])
        activeAfter <- readMVar (P.installedG session)
        (identityAfter,afterEdit) <- P.scoreSnapshotG tidal
        let onsets live = [maybe [] (P.onsetsG M.empty t . psPattern) (M.lookup i live)
                          | t <- [0,6], i <- ["1","2","3"]]
            scoreHits active = case active of
              Just (P.InstalledScore _ _ set) -> length (queryArc (lane (P.scoresG set M.! 0) (head . snd)) (Arc 0 1))
              Nothing -> 0
        assert "failed cross-section edit preserves score" (scoreHits activeBefore == 1 && scoreHits activeAfter == 1)
        assert "failed cross-section edit preserves playback" (identityBefore == identityAfter && onsets before == onsets afterEdit)
  instrument 3 crossSectionVoice
  rejectCrossEdit trio
  P.hush trio
  let guardedVoices = take 2 voices ++ [crossSectionVoice]
  let guardedMovements = [P.Movement "Trio" 0 spec sheet guardedVoices]
  guarded <- activate guardedMovements [("Trio",P.at 0 0)]
  mapM_ (uncurry (P.instrument guarded 0)) (zip [1..] voices)
  streamReplace tidal "3" silence
  rejectCrossEdit guarded
  P.hush guarded
  after <- tracks
  cleared <- readMVar (P.installedG guarded)
  assert "hush clears tracks and ownership" (M.null after && maybe True (const False) cleared)
  -- Reuse the same three-instrument renderer for a nested score.
  let second = Phrase 4 [("C",["bd*5","cp*6","hh*7"]),("D",["bd*8","cp*9","hh*10"])]
      nestedMovements = [P.Movement "Intro" 0 spec sheet voices, P.Movement "Finale" 127 spec second voices]
      nestedWritten = [("Intro",P.at 0 0),("Finale",P.stagger [8,10,12] 20 1)]
  reject (void (activate nestedMovements [("Intro",P.only 0 0 8 0)]))
  nested <- activate nestedMovements nestedWritten
  P.placementSection nested 0 "Finale" (P.stagger [8,10,12] 20 1)
  expect "nested stagger first edge" 8 [5,1,1]
  expect "nested stagger second edge" 10 [5,6,1]
  expect "nested stagger last edge" 12 [8,9,10]
  expect "nested finite endpoint" 20 [0,0,0]
  P.placementSection nested 0 "Intro" (P.at 1 0)
  P.placementSection nested 0 "Finale" (P.stagger [9,11,13] 20 1)
  expect "independent parent edit retains first entrance" 0 [0,0,0]
  expect "later parent edit" 9 [5,1,1]
  d2 silence
  P.childSection nested 1 "C" ["bd*3","cp*4","hh*2"]
  expect "child edit changes nested playback, preserving native silence" 11 [3,0,1]
  P.instrument nested 1 2 (voices !! 1)
  expect "rejoin uses latest child" 11 [3,4,1]
  snapshot <- P.identityG tidal
  reject (P.placementSection nested 0 "Finale" (P.stagger [8,10] 20 1))
  reject (P.placementSection nested 0 "Finale" (P.stagger [8,10,12] 7 1))
  reject (P.placementSection nested 0 "Missing" (P.at 0 0))
  reject (P.childSection nested 1 "C" ["bd",error "bad nested cell","hh"])
  afterRejected <- P.identityG tidal
  assert "malformed nested edits preserve identity" (snapshot==afterRejected)
  expect "malformed nested edits preserve latest score" 11 [3,4,1]
  -- The new end includes cycle 23, outside both the local preview and original parent.
  let delayed bad score = Pattern (\st ->
        if bad && start (arc st) < 24 && stop (arc st) > 23
        then error "late dependency" else query (head voices score) st) Nothing Nothing
      dependent score@(Phrase _ rows) =
        delayed (length (queryArc (head (snd (head rows))) (Arc 0 1)) == 2) score
  P.placementSection nested 0 "Finale" (P.stagger [9,11,13] 26 1)
  reject (P.instrument nested 1 1 (delayed True))
  P.instrument nested 1 1 dependent
  streamReplace tidal "1" silence
  beforeLate <- P.identityG tidal
  reject (P.childSection nested 1 "C" ["bd*2","cp","hh"])
  afterLate <- P.identityG tidal
  assert "late error behind native silence leaves stream intact" (beforeLate==afterLate)
  P.instrument nested 1 1 dependent
  expect "rejoin uses uncorrupted score" 17 [3,4,2]
  P.hush nested
  P.instrument nested 1 2 (voices !! 1)
  expect "independent finale rehearsal after hush" 0 [0,6,0]
  P.hush nested
  putStrLn "Independent trio: passive load, edits, loop, native takeover, rejoin, restore, nested placements and hush passed"
