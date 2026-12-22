{-# LANGUAGE OverloadedStrings #-}
-- A separate composition using only the reusable engine and stock Tidal.
import qualified Arrangement as A
import Groove (Phrase(..), lane, replaceRow)
import Variation
import qualified Performance as P
import Sound.Tidal.Context hiding (frames)
import Control.Concurrent (readMVar, threadDelay)
import Control.Exception (try, SomeException, IOException)
import Control.Monad (unless)
import qualified Data.Map.Strict as M

voicePolicy :: VoicePolicy
voicePolicy = VoicePolicy [2,1,3,4,5,6,7,8] 2 [1] [1,2]

bands :: [A.Band]
bands =
  [ A.Band "Stone" 0 2 ["Single","Double"] (voices 2 ["bd","bd*2"] ["sn","sn*2"])
  , A.Band "Glass" 127 1 ["Triplet","Four"] (voices 1 ["hh*3","hh*4"] ["cp","cp*2"])
  ]
  where
    voices width first second = zipWith editable [1,2]
      [s (lane (Phrase width first) id),s (lane (Phrase width second) id)]
      ++ replicate 6 silence
    editable i p = varyG (voiceMoveForG voicePolicy i) i p silence

windows :: [[A.Window]]
windows = [[A.Window 0 4 0,A.Window 4 8 1],
           [A.Window 2 6 1]] ++ replicate 6 []

policy :: A.Policy
policy = A.Policy (\t i _ -> t==4 && i==1) (const id) (\_ _ -> False)
  (\_ _ _ _ -> False) (\_ _ -> id)

composition :: A.Arrangement
composition = either error id (A.arrangement bands windows policy)

tracks :: [ControlPattern]
tracks = [A.mappedLane composition (A.scheduled composition) i | i <- [1..8]]

assert :: String -> Bool -> IO ()
assert label ok = unless ok (error label)

main :: IO ()
main = do
  let st t vs = State (Arc t (t+1)) vs
      events t vs i = query (tracks !! (i-1)) (st t vs)
      count t vs i = length (events t vs i)
      invalid = either (const True) (const False)
  let loopSchedule t _ = A.scheduledBand composition 0 t
      edits = M.singleton (0,3) (A.Override (s "improv*3"))
      looping = A.mappedLaneWith composition edits loopSchedule 3
      repeatedFrame t state = A.positionsWith composition edits loopSchedule t state 3
  assert "periodic explicit schedule allows an edit in a written rest"
    (all (\t -> length (query looping (st t M.empty)) == 3 &&
       repeatedFrame t (st t M.empty) == (loopSchedule t 3,loopSchedule t 3,False)) [0,2,3,4,8])
  let rows = Phrase 2 [("A",1::Int),("B",2)]
  assert "replace exactly one named row without moving it" (case replaceRow fst "B" ("B",3) rows of
    Right (Phrase 2 values) -> values == [("A",1),("B",3)]
    _ -> False)
  assert "reject unknown, mismatched and duplicate keys"
    (invalid (replaceRow fst "C" ("C",3) rows) &&
     invalid (replaceRow fst "B" ("C",3) rows) &&
     invalid (replaceRow fst "B" ("B",3) (Phrase 2 [("B",1::Int),("B",2)])))
  -- Hold the second row's composed rest even when XY requests the first.
  let composed = M.singleton (0,1) (A.Composed (s (lane (Phrase 2 ["bd*3",silence]) id)))
      restSchedule _ _ = 1
      composedLane = A.mappedLaneWith composition composed restSchedule 1
      composedPosition t vs = A.positionsWith composition composed restSchedule t (st t vs) 1
      soundSchedule _ _ = 0
      loopSound = A.mappedLaneWith composition composed soundSchedule 1
  assert "loop checks the selected anchor's phase"
    (all (\t -> null (query composedLane (st t M.empty)) && composedPosition t M.empty == (1,1,True)
       && length (query loopSound (st t M.empty)) == 3) [0,2,6,8])
  let filledRest = M.singleton (0,3) (A.Composed (s (lane (Phrase 2 ["bd*3",silence]) id)))
      filledLane = A.mappedLaneWith composition filledRest loopSchedule 3
  assert "composed material can add hits to a previously written rest"
    (length (query filledLane (st 0 M.empty)) == 3 && null (query filledLane (st 2 M.empty)))
  assert "malformed width" (invalid (A.arrangement ((head bands) { A.bandWidth = 0 }:tail bands) windows policy))
  assert "fractional width" (invalid (A.arrangement ((head bands) { A.bandWidth = 1/2 }:tail bands) windows policy))
  assert "malformed track count" (invalid (A.arrangement bands [[]] policy))
  assert "overlapping windows" (invalid (A.arrangement bands ([A.Window 0 4 0,A.Window 3 6 1]:tail windows) policy))
  assert "scheduled anchors" (map (\t -> A.scheduled composition t 1) [0,2,4,5,8] == [0,1,2,3,-1])
  assert "independent phrase schedules" (map (\t -> count t M.empty 1) [0,2,4,5,8] == [1,2,3,4,0]
    && map (\t -> count t M.empty 2) [0,2,3,6] == [0,1,2,0])
  stream <- startStream defaultConfig{cCtrlListen=False,cEnableLink=False,cVerbose=False} []
  assert "no targets" (null (sCxs stream))
  initial <- P.identityG stream
  installed <- P.newInstalledG
  P.rewriteTrackedG stream installed 8 (initial,M.empty) (const P.StartG) (const tracks) (const (return ())) (const (Right M.empty)) (resetControlsG voicePolicy)
  Just score@(P.InstalledScore _ playMap _) <- readMVar installed
  active <- P.identityG stream
  let frames vs t = P.trackFramesG (A.positions composition) tracks t vs playMap
  assert "tracked installation" (M.size playMap == 8 &&
    P.writtenStepsG (head (frames M.empty 2)) == [0,0.5])
  streamSetCycle stream 2
  threadDelay 200000
  now <- streamGetnow stream
  assert "seek" (now >= 1.9 && now < 2.5)
  setControlG voicePolicy stream 8 0
  muted <- readMVar (sStateMV stream)
  assert "different controller voice mapping" (count 2 muted 2 == 0 && count 2 muted 1 == 2
    && controlValuesG voicePolicy 2 (st 2 muted) !! 8 == 0
    && null (P.performedStepsG (frames muted 2 !! 1)))
  stillActive <- P.identityG stream
  assert "edit keeps installation" (stillActive == active)
  resetControlsG voicePolicy stream
  setControlG voicePolicy stream 17 64
  repeated <- readMVar (sStateMV stream)
  assert "factor and protection" (count 2 repeated 1 == 8 && count 4 repeated 1 == 3
    && controlValuesG voicePolicy 2 (st 2 repeated) !! 17 == 64)
  resetControlsG voicePolicy stream
  setControlG voicePolicy stream 0 127
  setControlG voicePolicy stream 1 127
  selected <- readMVar (sStateMV stream)
  assert "XY selection" (A.positions composition 0 (st 0 selected) 1 == (0,3,False)
    && count 0 selected 1 == 4)
  assert "protected handover" (A.positions composition 4 (st 4 selected) 1 == (2,2,True)
    && events 4 selected 1 == events 4 M.empty 1)
  let composedGlass = M.singleton (1,1) (A.Composed (s "edit*5"))
      composedMix = A.mappedLaneWith composition composedGlass (A.scheduled composition) 1
  assert "composed replacement respects protected and cross-band material"
    (query composedMix (st 4 selected) == events 4 M.empty 1 &&
     query composedMix (st 0 selected) == events 0 selected 1 &&
     length (query composedMix (st 5 M.empty)) == 5)
  setControlG voicePolicy stream 0 0
  setControlG voicePolicy stream 1 0
  firstSelected <- readMVar (sStateMV stream)
  assert "edited rest stays silent against XY" (composedPosition 2 firstSelected == (1,1,True)
    && null (query composedLane (st 2 firstSelected)))
  resetControlsG voicePolicy stream
  restored <- readMVar (sStateMV stream)
  assert "reset and stop" (events 2 restored 1 == events 2 M.empty 1 && count 8 restored 1 == 0)
  let render edits = [A.mappedLaneWith composition (M.map A.Override (M.mapKeys ((,) 1) edits))
                       (A.scheduled composition) i | i <- [1..8]]
      rewrite change reset = P.rewriteTrackedG stream installed 8 (initial,M.empty) (const P.FollowG) render (P.validatePatternsG [Arc 0 8] . M.elems) (Right . change) reset
      apply i p = rewrite (M.insert i p) (const (return ()))
      readInstalled = readMVar (sPMapMV stream)
      played pm vs t i = P.onsetsG vs t (psPattern (pm M.! show i))
      original pm vs t i = played pm vs t i == P.onsetsG vs t (tracks !! (i-1))
  rewrite (M.insert 1 (s "edit*5") . M.insert 2 (s "edit*6")) (const (return ()))
  editedMap <- readInstalled
  Just editedScore <- readMVar installed
  editedIdentity <- P.identityG stream
  assert "tracked replacement identity" (let P.InstalledScore ident _ _ = editedScore in editedIdentity == ident)
  assert "edits follow individual schedule and protected handover"
    (length (played editedMap M.empty 5 1) == 5 && length (played editedMap M.empty 3 2) == 6
      && original editedMap M.empty 4 1 && original editedMap M.empty 0 1
      && original editedMap M.empty 6 2 && original editedMap M.empty 8 1)
  assert "replacement must be scheduled even when XY selects it"
    (original editedMap selected 0 1)
  assert "stable event track IDs"
    (all (\e -> M.lookup "_id_" (value e) == Just (VS "1"))
       (queryArc (psPattern (editedMap M.! "1")) (Arc 5 6)))
  assert "replacement does not grow history"
    (all (\i -> length (psHistory (editedMap M.! show i)) == length (psHistory (playMap M.! show i))) [1..8 :: Int])
  -- Preview a malformed future pattern; neither reset nor map replacement
  -- may run after rejection.
  setControlG voicePolicy stream 8 0
  rejected <- try (rewrite (M.insert 1 (s "bd [")) (resetControlsG voicePolicy)) :: IO (Either SomeException ())
  afterReject <- P.identityG stream
  rejectControls <- readMVar (sStateMV stream)
  assert "rejected preview retains both edits, identity and controls"
    (invalid rejected && afterReject == editedIdentity && controlValuesG voicePolicy 5 (st 5 rejectControls) !! 8 == 0)
  resetControlsG voicePolicy stream
  rewrite (M.delete 1) (const (return ()))
  partial <- readInstalled
  assert "single restore retains other replacement"
    (original partial M.empty 5 1 && length (played partial M.empty 3 2) == 6)
  setControlG voicePolicy stream 8 0
  rewrite (const M.empty) (resetControlsG voicePolicy)
  fullyRestored <- readInstalled
  restoredControls <- readMVar (sStateMV stream)
  assert "full restore resets every lane and controller"
    (and [original fullyRestored restoredControls t i | i <- [1..8], t <- [0..8]]
      && controlValuesG voicePolicy 2 (st 2 restoredControls) !! 8 == 64)
  -- A foreign replacement can arrive while a host is preparing its preview.
  raced <- try (P.rewriteTrackedG stream installed 8 (initial,M.empty) (const P.FollowG) render
    (\_ -> streamReplace stream "1" (s "raw")) Right (const (return ()))) :: IO (Either IOException ())
  assert "commit checks identity again after preview" (invalid raced)
  streamReplace stream "1" (s "raw")
  apply 1 silence
  rawMap <- readInstalled
  assert "tracked edit preserves native replacement"
    (all (\e -> M.lookup "s" (value e) == Just (VS "raw"))
      (queryArc (psPattern (rawMap M.! "1")) (Arc 5 6)))
  streamReplace stream "1" silence
  streamReplace stream "16" (s "native*3")
  rewrite (M.insert 2 (s "edit*7")) (const (return ()))
  mixedMap <- readInstalled
  assert "native silence and track sixteen survive edits"
    (null (played mixedMap M.empty 5 1) && length (played mixedMap M.empty 5 16)==3)
  streamMute stream "2"
  rewrite id (const (return ()))
  Just (P.InstalledScore _ claims _) <- readMVar installed
  mutedMap <- readInstalled
  following <- P.followingTracksG claims mutedMap
  assert "mute preserves follower ownership and native silence detaches"
    (M.member "2" following && M.notMember "1" following && psMute (mutedMap M.! "2"))
  let actualFrames pm = P.trackFramesG (A.positions composition) tracks 3 M.empty pm
      playedFrame pm i = P.performedStepsG (actualFrames pm !! (i-1))
  assert "muted follower reports no performed hits" (null (playedFrame mutedMap 2))
  streamSolo stream "2"
  soloMap <- readInstalled
  assert "solo overrides mute, as in Tidal Process"
    (psMute (soloMap M.! "2") && psSolo (soloMap M.! "2") &&
      length (playedFrame soloMap 2)==7 && all (null . playedFrame soloMap) [1,3,4,5,6,7,8])
  streamUnsoloAll stream
  unsoloMap <- readInstalled
  assert "unsolo restores mute without detaching follower"
    (psMute (unsoloMap M.! "2") && null (playedFrame unsoloMap 2))
  streamUnmuteAll stream
  unmutedMap <- readInstalled
  assert "unmute restores the same edited follower" (length (playedFrame unmutedMap 2)==7)
  streamAll stream (# gain 0.1)
  globalError <- try (rewrite id (const (return ()))) :: IO (Either IOException ())
  assert "global transform rejects tracked edit" (invalid globalError)
  streamAll stream id
  P.rewriteTrackedG stream installed 8 (initial,M.empty) (const (P.ClaimG 1)) render (const (return ())) (Right . M.delete 1) (const (return ()))
  rejoined <- readInstalled
  assert "explicit instrument claim rejoins score and leaves track sixteen"
    (original rejoined M.empty 5 1 && length (played rejoined M.empty 5 16)==3)
  P.hushTrackedG stream installed (resetControlsG voicePolicy)
  emptyMap <- readInstalled
  cleared <- readMVar installed
  assert "hush clears ownership and native tracks" (M.null emptyMap && maybe True (const False) cleared)
  putStrLn "PASS independent composition, schedule, XY, protection, controller edit/feedback/reset and stops"
