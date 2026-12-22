{-# LANGUAGE OverloadedStrings #-}
module Performance where

import Sound.Tidal.Context hiding (mask)
import Variation
import ControlBridge (openBridgeG)
import qualified Control.Concurrent as CC
import Control.Exception (evaluate, mask)
import Control.DeepSeq (deepseq)
import Control.Monad (unless)
import qualified Data.List as L
import qualified Data.Map.Strict as M
import Data.String (fromString)
import System.Mem.StableName

gfG :: Stream -> String -> Pattern Double -> IO ()
gfG stream k = streamSetF stream ("groove." ++ k)

giG :: Stream -> String -> Pattern Int -> IO ()
giG stream k = streamSetI stream ("groove." ++ k)

padG :: Stream -> Pattern Double -> Pattern Double -> IO ()
padG stream x y = gfG stream "x" x >> gfG stream "y" y >> giG stream "pad" 1

morphG, sweepG, alignG, spinG, accentsG, improvG :: VoicePolicy -> Stream -> IO ()
morphG policy stream = resetControlsG policy stream >> padG stream (slow 16 saw) 0
sweepG policy stream = resetControlsG policy stream >> padG stream (slow 16 sine) (slow 8 tri)
alignG policy stream = resetControlsG policy stream >> giG stream "relation" 1
spinG policy stream = resetControlsG policy stream >> giG stream "rotate" 2 >> giG stream "multiply" 1
accentsG policy stream = alignG policy stream >> gfG stream "accent" 1
improvG policy stream = sweepG policy stream >> gfG stream "density" "<0.75 1 1.15 1>" >>
  gfG stream "variation" 0.3 >> giG stream "seed" 7 >> giG stream "relation" "<0 2 3 1>"

positionG :: Stream -> IO ()
positionG stream = streamGetnow stream >>= print . (floor :: Time -> Int)

readGState :: Stream -> IO ValueMap
readGState = CC.readMVar . sStateMV

onsetsG :: ValueMap -> Time -> ControlPattern -> [Time]
onsetsG vs t p = L.sort [start w-t | e <- query p (State (Arc t (t+1)) vs),
                                        Just w <- [whole e], start w == start (part e)]

viewG :: Stream -> [ControlPattern] -> Time -> IO ()
viewG stream patterns t = do
  vs <- readGState stream
  mapM_ (\(i,p) -> print (i,onsetsG vs t p)) (zip [1 :: Int ..] patterns)

installG :: Stream -> [ControlPattern] -> IO ()
installG stream patterns =
  mapM_ (uncurry (streamReplace stream)) (zip (map (fromString . show) [1 :: Int ..]) patterns)

playG :: VoicePolicy -> Stream -> Time -> [ControlPattern] -> IO ()
playG policy stream tempo patterns =
  resetControlsG policy stream >> streamSetCPS stream tempo >>
  installG stream patterns >> streamSetCycle stream 0

-- The composition selects the point followed when the pad is inactive.
feedbackG :: VoicePolicy -> (Time -> (Int,Int)) -> Time -> State -> [Int]
feedbackG policy follow t st = case xy (liveMove st{arc=Arc (sam t) (sam t)}) of
  Just _ -> values
  Nothing -> let (x,y) = follow t in [x,y] ++ drop 2 values
  where values = controlValuesG policy t st

setFollowControlG :: VoicePolicy -> (Time -> (Int,Int)) -> Stream -> Int -> Int -> IO ()
setFollowControlG policy follow stream i v = do
  t <- streamGetnow stream
  vs <- readGState stream
  let st = State (Arc (sam t) (sam t)) vs
      (x,y) = follow t
      coordinate value = pure (fromIntegral value / 127)
  if i>=0 && i<2 && v>=0 && v<=127 && xy (liveMove st)==Nothing
    then padG stream (coordinate (if i==0 then v else x)) (coordinate (if i==1 then v else y))
    else setControlG policy stream i v

startControlBridgeG :: VoicePolicy -> IO (Time -> (Int,Int)) -> Stream -> Int -> Int -> IO (IO ())
startControlBridgeG policy getFollow = openBridgeG feedback applyControl
  where feedback t st = (\follow -> feedbackG policy follow t st) <$> getFollow
        applyControl stream i v = getFollow >>= \follow -> setFollowControlG policy follow stream i v

-- Reusable stream identity and staged edits. Session tokens and publication
-- lifetime belong to the host adapter.
type StreamIdentity = (StableName PlayMap, StableName (ControlPattern -> ControlPattern))
data InstalledScore a = InstalledScore StreamIdentity PlayMap a

stableG :: a -> IO (StableName a)
stableG x = evaluate x >>= makeStableName

identityG :: Stream -> IO StreamIdentity
identityG stream = fst <$> scoreSnapshotG stream

scoreSnapshotG :: Stream -> IO (StreamIdentity, PlayMap)
scoreSnapshotG stream =
  CC.withMVar (sPMapMV stream) $ \tracks ->
    CC.withMVar (sGlobalFMV stream) $ \transform -> do
      ident <- (,) <$> stableG tracks <*> stableG transform
      return (ident,tracks)

sameStreamG :: Stream -> Stream -> Bool
sameStreamG a b = sPMapMV a == sPMapMV b && sGlobalFMV a == sGlobalFMV b && sStateMV a == sStateMV b

newInstalledG :: IO (CC.MVar (Maybe (InstalledScore a)))
newInstalledG = CC.newMVar Nothing

-- Native replacement creates a different Pattern even when replacing silence.
-- Mute and solo alter PlayState but retain the Pattern.
followingTracksG :: PlayMap -> PlayMap -> IO PlayMap
followingTracksG owned live = M.traverseMaybeWithKey match owned
  where match key old = case M.lookup key live of
          Nothing -> return Nothing
          Just current -> do
            a <- stableG (psPattern old)
            b <- stableG (psPattern current)
            return (if a==b then Just current else Nothing)

-- Hush clears all streams, including native ones, and discards claims.
hushTrackedG :: Stream -> CC.MVar (Maybe (InstalledScore a)) -> (Stream -> IO ()) -> IO ()
hushTrackedG stream installed reset =
  CC.modifyMVarMasked_ installed $ \_ ->
    CC.modifyMVarMasked (sStateMV stream) $ \vs ->
      CC.modifyMVarMasked (sPMapMV stream) $ \_ -> do
        cell <- CC.newMVar vs
        reset (stream {sStateMV = cell})
        controls <- CC.readMVar cell
        return (M.empty,(controls,Nothing))

-- Preview neutral resolved events, including delayed notation errors. Hosts
-- supply the finite arcs and may validate material hidden by a live override.
validatePatternsG :: [Arc] -> [ControlPattern] -> IO ()
validatePatternsG arcs patterns =
  deepseq [resolveState M.empty (queryArc p arc) | p <- patterns, arc <- arcs] (return ())

-- A section edit only replaces current followers. An instrument explicitly
-- claims its lane. Journey startup claims followers and unused lanes.
data ClaimG = FollowG | ClaimG Int | StartG

rewriteTrackedG :: Stream -> CC.MVar (Maybe (InstalledScore a)) -> Int
  -> (StreamIdentity,a) -> ClaimG -> (a -> [ControlPattern]) -> (a -> IO ())
  -> (a -> Either String a) -> (Stream -> IO ()) -> IO ()
rewriteTrackedG stream installed lanes (initial,base) claim render validate change reset = mask $ \restore ->
  CC.modifyMVarMasked_ installed $ \active -> do
    (expected,previousTracks) <- scoreSnapshotG stream
    unless (snd expected == snd initial) (fail "Restore the stock global transform with all id before editing the score")
    let (owned,previous) = case active of
          Just (InstalledScore _ tracks edits) -> (tracks,edits)
          Nothing -> (M.empty,base)
    following <- followingTracksG owned previousTracks
    let claimed i = M.member (show i) following || case claim of
          FollowG -> False
          ClaimG j -> i==j
          StartG -> M.notMember (show i) previousTracks
    next <- either fail pure (change previous)
    let patterns = render next
    restore $ do
      validate next
      unless (length patterns == lanes) (fail "Invalid tracked lane count")
      mapM_ evaluate patterns
    let update i p = M.alter (Just . replace) (show i)
          where replace old = (maybe (PlayState silence False False []) id old)
                  { psPattern = p # pS "_id_" (pure (show i)) }
        selected = [(i,p) | (i,p) <- zip [1..lanes] patterns, claimed i]
        newTracks = L.foldl' (\m (i,p) -> update i p m) previousTracks selected
    prepared <- evaluate newTracks
    let followers = M.filterWithKey (\key _ -> key `elem` map (show . fst) selected) prepared
    mapM_ (stableG . psPattern) followers
    CC.modifyMVarMasked (sStateMV stream) $ \vs ->
      CC.modifyMVarMasked (sPMapMV stream) $ \tracks ->
        CC.withMVar (sGlobalFMV stream) $ \transform -> do
          current <- (,) <$> stableG tracks <*> stableG transform
          unless (current == expected) (fail "Stream changed during tracked edit")
          staged <- CC.newMVar vs
          reset (stream {sStateMV = staged})
          newState <- CC.readMVar staged
          ident <- (,) <$> stableG prepared <*> stableG transform
          return (prepared,(newState,Just (InstalledScore ident followers next)))

-- Match Tidal doTick's lock order. Apply setters to a private state cell
-- so they never retake the live state lock while the play map is held.
guardedEditG :: Stream -> StreamIdentity -> (Stream -> IO ()) -> IO ()
guardedEditG stream expected edit = CC.modifyMVar_ (sStateMV stream) $ \vs ->
  CC.withMVar (sPMapMV stream) $ \tracks ->
    CC.withMVar (sGlobalFMV stream) $ \transform -> do
      current <- (,) <$> stableG tracks <*> stableG transform
      if current /= expected then return vs else do
        staged <- CC.newMVar vs
        edit (stream {sStateMV = staged})
        CC.readMVar staged

-- Host adapters encode the frame. The engine provides written and performed
-- onset positions and the composition's scheduled and selected anchor.
data TrackFrame = TrackFrame
  { trackNumberG :: Int
  , writtenStepsG :: [Double]
  , performedStepsG :: [Double]
  , trackPositionG :: (Int,Int,Bool)
  }

trackFramesG :: (Time -> State -> Int -> (Int,Int,Bool)) -> [ControlPattern] -> Time -> ValueMap -> PlayMap -> [TrackFrame]
trackFramesG positions patterns now vs tracks =
  [ TrackFrame i (steps M.empty p) (if audible i then maybe [] (steps vs . psPattern) (M.lookup (show i) tracks) else []) (positions t state i)
  | (i,p) <- zip [1..] patterns ]
  where t = sam now
        state = State (Arc t t) vs
        steps values = map fromRational . onsetsG values t
        audible i = case M.lookup (show i) tracks of
          Just lane -> if any psSolo tracks then psSolo lane else not (psMute lane)
          Nothing -> False
