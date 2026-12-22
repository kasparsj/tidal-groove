{-# LANGUAGE OverloadedStrings #-}
module Performance where

import Sound.Tidal.Context hiding (mask)
import Variation
import Groove (Phrase(..), replaceRow)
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

-- A score may have any number of named sections and independent instruments.
-- The host describes its row vocabulary and preview placements, and can supply
-- its own arrangement renderer for a scheduled performance.
data ScoreSpec row cell = ScoreSpec
  { sectionNameG :: row -> String
  , parseSectionG :: String -> [cell] -> Either String row
  , rawPatternsG :: row -> [ControlPattern]
  , previewOffsetsG :: [Time]
  }

data SetG row = SetG
  { standaloneG :: !Bool
  , partsG :: !(M.Map Int (Phrase row -> ControlPattern))
  , scoreG :: !(Phrase row)
  , loopG :: !(Maybe Int)
  }

writtenSetG :: Phrase row -> Bool -> SetG row
writtenSetG score standalone = SetG standalone M.empty score Nothing

effectiveVoices :: [Phrase row -> ControlPattern] -> SetG row -> [Phrase row -> ControlPattern]
effectiveVoices voices set = zipWith (\i voice -> M.findWithDefault voice i (partsG set)) [1..] voices

-- The basic renderer repeats the complete phrase, or loops the chosen section
-- while still passing the complete score to each instrument.
renderPhrase :: [Phrase row -> ControlPattern] -> SetG row -> [ControlPattern]
renderPhrase voices set = zipWith (\i p -> applyLoop p # orbit (pure i)) [0..] patterns
  where
    patterns = map ($ scoreG set) (effectiveVoices voices set)
    Phrase width _ = scoreG set
    applyLoop p = case loopG set of
      Nothing -> p
      Just i -> timeLoop (pure width) (rotL (fromIntegral i * width) p)

writtenReference :: (SetG row -> [ControlPattern]) -> Phrase row -> SetG row -> [ControlPattern]
writtenReference render score set =
  render ((writtenSetG score (standaloneG set)) {loopG = loopG set})

data Composition row cell = Composition
  { compositionStreamG :: Stream
  , installedG :: CC.MVar (Maybe (InstalledScore (SetG row)))
  , initialIdentityG :: StreamIdentity
  , scoreSpecG :: ScoreSpec row cell
  , writtenScoreG :: Phrase row
  , writtenVoicesG :: [Phrase row -> ControlPattern]
  , renderScoreG :: SetG row -> [ControlPattern]
  , resetScoreControlsG :: Stream -> IO ()
  }

previewArcs :: ScoreSpec row cell -> Phrase row -> [Arc]
previewArcs spec (Phrase width rows) =
  [Arc offset (offset + width * fromIntegral (length rows)) | offset <- previewOffsetsG spec]

newComposition :: Stream -> ScoreSpec row cell -> Phrase row
  -> [Phrase row -> ControlPattern] -> (SetG row -> [ControlPattern])
  -> (Stream -> IO ()) -> IO (Composition row cell)
newComposition stream spec score@(Phrase width rows) voices render reset = do
  let names = map (sectionNameG spec) rows
      arcs = previewArcs spec score
  unless (width > 0 && not (null rows) && not (null voices) && not (null arcs))
    (fail "Expected positive section width, sections, instruments and preview offsets")
  unless (length names == length (L.nub names) && all (not . null) names)
    (fail "Expected distinct nonempty section names")
  validatePatternsG arcs (concatMap (rawPatternsG spec) rows)
  validatePatternsG arcs (map ($ score) voices)
  initial <- identityG stream
  installed <- newInstalledG
  return (Composition stream installed initial spec score voices render reset)

rewriteComposition :: Composition row cell -> ClaimG -> (SetG row -> IO ())
  -> (SetG row -> Either String (SetG row)) -> (Stream -> IO ()) -> IO ()
rewriteComposition composition claim =
  rewriteTrackedG (compositionStreamG composition) (installedG composition)
    (length (writtenVoicesG composition))
    (initialIdentityG composition, writtenSetG (writtenScoreG composition) True)
    claim (renderScoreG composition)

sectionIndex :: Composition row cell -> String -> Either String Int
sectionIndex composition name = maybe (Left ("Unknown section " ++ name)) Right
  (L.elemIndex name (map (sectionNameG (scoreSpecG composition)) rows))
  where Phrase _ rows = writtenScoreG composition

section :: Composition row cell -> String -> [cell] -> IO ()
section composition name cells = do
  row <- either fail pure (parseSectionG spec name cells)
  index <- either fail pure (sectionIndex composition name)
  let update set = do
        next <- replaceRow (sectionNameG spec) name row (scoreG set)
        let Phrase _ rows = next
        deepseq (map (sectionNameG spec) rows) (Right (set {scoreG = next}))
      validate set = do
        validatePatternsG (previewArcs spec (scoreG set)) (rawPatternsG spec row)
        let Phrase width _ = scoreG set
            start = width * fromIntegral index
            arcs = [Arc (base+start-1) (base+start+width+1) | base <- previewOffsetsG spec]
            composed = map ($ scoreG set) (writtenVoicesG composition)
            edited = map ($ scoreG set) (M.elems (partsG set))
        -- Validate hidden written voices as well as edited voices before reconnecting.
        validatePatternsG arcs (composed ++ edited)
  rewriteComposition composition FollowG validate update (const (return ()))
  where spec = scoreSpecG composition

instrument :: Composition row cell -> Int -> (Phrase row -> ControlPattern) -> IO ()
instrument composition i voice = do
  let count = length (writtenVoicesG composition)
  unless (i >= 1 && i <= count) (fail ("Choose a voice from 1 to " ++ show count))
  rewriteComposition composition (ClaimG i)
    (\set -> validatePatternsG (previewArcs (scoreSpecG composition) (scoreG set)) [voice (scoreG set)])
    (\set -> Right (set {partsG = M.insert i voice (partsG set)})) (const (return ()))

switchLoop :: Composition row cell -> Maybe Int -> IO ()
switchLoop composition index = rewriteComposition composition FollowG (const (return ()))
  (\set -> if standaloneG set then Right (set {loopG = index})
    else Left "Section loops are available only in standalone mode") (const (return ()))

loopSection :: Composition row cell -> String -> IO ()
loopSection composition name = either fail (switchLoop composition . Just) (sectionIndex composition name)

returnToScore :: Composition row cell -> IO ()
returnToScore composition = switchLoop composition Nothing

restoreWritten :: Composition row cell -> IO ()
restoreWritten composition = rewriteComposition composition FollowG (const (return ()))
  (Right . writtenSetG (writtenScoreG composition) . standaloneG) (resetScoreControlsG composition)

hush :: Composition row cell -> IO ()
hush composition = hushTrackedG (compositionStreamG composition) (installedG composition) (resetScoreControlsG composition)

startJourney :: Composition row cell -> Time -> IO ()
startJourney composition tempo = do
  rewriteComposition composition StartG (const (return ()))
    (const (Right (writtenSetG (writtenScoreG composition) False))) (resetScoreControlsG composition)
  streamSetCPS stream tempo
  streamSetCycle stream 0
  where stream = compositionStreamG composition

currentFollow :: Composition row cell -> (Time -> (Int,Int))
  -> (SetG row -> Time -> (Int,Int)) -> IO (Time -> (Int,Int))
currentFollow composition fallback follow = do
  active <- CC.readMVar (installedG composition)
  return (case active of Just (InstalledScore _ _ set) -> follow set; Nothing -> fallback)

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
