{-# LANGUAGE OverloadedStrings #-}
module Performance where

import Sound.Tidal.Context hiding (mask)
import Variation
import Groove (Phrase(..), replaceRow)
import ControlBridge (openBridgeG)
import qualified Arrangement as A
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
  -> (StreamIdentity,a) -> (a -> ClaimG) -> (a -> [ControlPattern]) -> (a -> IO ())
  -> (a -> Either String a) -> (Stream -> IO ()) -> IO ()
rewriteTrackedG stream installed lanes (initial,base) claim render validate change reset = mask $ \restore ->
  CC.modifyMVarMasked_ installed $ \active -> do
    (expected,previousTracks) <- scoreSnapshotG stream
    unless (snd expected == snd initial) (fail "Restore the stock global transform with all id before editing the score")
    let (owned,previous) = case active of
          Just (InstalledScore _ tracks edits) -> (tracks,edits)
          Nothing -> (M.empty,base)
    following <- followingTracksG owned previousTracks
    let claimed i = M.member (show i) following || case claim previous of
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
  }

data Movement row cell = Movement
  { movementNameG :: String
  , movementYG :: Int
  , movementSpecG :: ScoreSpec row cell
  , movementScoreG :: Phrase row
  , movementVoicesG :: [Phrase row -> ControlPattern]
  }

data Placement = Placement Int [(Int,Int)] (Maybe Int) Bool deriving (Eq,Show)

at :: Int -> Int -> Placement
at start key = Placement key [(0,start)] Nothing False

stagger :: [Int] -> Int -> Int -> Placement
stagger starts end key = Placement key (zip [1..] starts) (Just end) True

only :: Int -> Int -> Int -> Int -> Placement
only lane start end key = Placement key [(lane,start)] (Just end) False

data SetG row = SetG
  { rehearsalG :: !(Maybe Int)
  , partsG :: !(M.Map (Int,Int) (Phrase row -> ControlPattern))
  , scoresG :: !(M.Map Int (Phrase row))
  , placementsG :: ![(String,Placement)]
  , loopG :: !(Maybe Int)
  }

writtenSetG :: [Movement row cell] -> [(String,Placement)] -> Maybe Int -> SetG row
writtenSetG movements placements rehearsal = SetG rehearsal M.empty
  (M.fromList (zip [0..] (map movementScoreG movements))) placements Nothing

effectiveVoices :: Int -> [Phrase row -> ControlPattern] -> SetG row -> [Phrase row -> ControlPattern]
effectiveVoices key voices set =
  zipWith (\i voice -> M.findWithDefault voice (key,i) (partsG set)) [1..] voices

windowsG :: Int -> SetG row -> Either String [[A.Window]]
windowsG lanes set = do
  let placements = placementsG set
      names = map fst placements
  unless (all (not . null) names && length names == length (L.nub names))
    (Left "Expected distinct nonempty placement names")
  mapM_ check (map snd placements)
  mapM windows [1..lanes]
  where
    duration key = case M.lookup key (scoresG set) of
      Just (Phrase width rows) -> floor (width * fromIntegral (length rows))
      Nothing -> 0
    check (Placement key starts end fullStagger) = do
      unless (duration key > 0) (Left "Unknown movement or invalid duration")
      unless (not (null starts) &&
        ((map fst starts == [0] && end == Nothing) || all (\i -> i>=1 && i<=lanes) (map fst starts)) &&
        length starts == length (L.nub (map fst starts)))
        (Left "Invalid placement lane list")
      unless (all (\(_,a) -> a>=0 && maybe True (>a) end) starts)
        (Left "Invalid placement entrance or end")
      unless (not fullStagger || length starts == lanes)
        (Left "Stagger must cover every lane")
    windows i = do
      let entries = [(a,key,end) | (_,Placement key starts end _) <- placementsG set,
                    (j,a) <- starts, j==i || j==0]
          entrances = map (\(a,_,_) -> a) entries
      unless (and (zipWith (<) entrances (drop 1 entrances)))
        (Left "Placement entrances must ascend per lane")
      return [A.Window a (min (maybe natural id end) next) key
             | ((a,key,end),following) <- zip entries (map Just (drop 1 entrances) ++ [Nothing]),
               let natural = maybe (a+duration key) id following,
               let next = maybe (maybe natural id end) id following]

scheduleG :: A.Arrangement -> SetG row -> Time -> Int -> Int
scheduleG ar set t i = case rehearsalG set of
  Nothing -> A.scheduled ar t i
  Just key -> maybe (A.scheduledBand ar key t) ((A.bandBases ar !! key) +) (loopG set)

data Composition row cell = Composition
  { compositionStreamG :: Stream
  , installedG :: CC.MVar (Maybe (InstalledScore (SetG row)))
  , initialIdentityG :: StreamIdentity
  , movementsG :: [Movement row cell]
  , writtenPlacementsG :: [(String,Placement)]
  , renderScoreG :: SetG row -> [ControlPattern]
  , resetScoreControlsG :: Stream -> IO ()
  , validateMetadataG :: SetG row -> IO ()
  }

writtenReference :: Composition row cell -> SetG row -> [ControlPattern]
writtenReference c set = renderScoreG c
  ((writtenSetG (movementsG c) (placementsG set) (rehearsalG set)) {loopG = loopG set})

-- Local phrase spans and every actual placement interval (plus neighbour
-- cycles) are derived from the current authored score and parent placements.
previewArcs :: Phrase row -> [Arc]
previewArcs (Phrase width rows) = [Arc (-1) (width * fromIntegral (length rows)+1)]

movementArcs :: Int -> [A.Window] -> [Arc]
movementArcs key windows =
  mergeArcs [Arc (fromIntegral a-1) (fromIntegral b+1) | A.Window a b j <- windows, j==key]

mergeArcs :: [Arc] -> [Arc]
mergeArcs = foldr join [] . L.sortOn start
  where join a [] = [a]
        join a (b:rest) | stop a >= start b = join (Arc (start a) (max (stop a) (stop b))) rest
                        | otherwise = a:b:rest

validationWindows :: Composition row cell -> SetG row -> IO [A.Window]
validationWindows c set = concat <$> either fail pure (windowsG (laneCountG c) set)

editArcs :: Composition row cell -> SetG row -> Int -> IO [Arc]
editArcs c set key = do
  windows <- validationWindows c set
  return (mergeArcs (previewArcs (scoresG set M.! key) ++ movementArcs key windows))

validateMovement :: Composition row cell -> SetG row -> Int -> IO ()
validateMovement c set key = do
  arcs <- editArcs c set key
  movement <- either fail pure (movementAt c key)
  let score@(Phrase _ rows) = scoresG set M.! key
      spec = movementSpecG movement
      voices = movementVoicesG movement ++ [voice | ((j,_),voice) <- M.toList (partsG set), j==key]
  validatePatternsG arcs (concatMap (rawPatternsG spec) rows ++ map ($ score) voices)

-- Validate the visible result independently of raw and composed source
-- validation. Query the actual contiguous spans, not just boundaries.
validateRendered :: Composition row cell -> SetG row -> IO ()
validateRendered c set = do
  windows <- validationWindows c set
  let arcs = case rehearsalG set of
        Just key -> previewArcs (scoresG set M.! key)
        Nothing -> case [(a,b) | A.Window a b _ <- windows] of
          [] -> []
          spans -> [Arc (fromIntegral (minimum (map fst spans))-1)
                        (fromIntegral (maximum (map snd spans))+1)]
  validatePatternsG arcs (renderScoreG c set)


newComposition :: Stream -> StreamIdentity -> [Movement row cell] -> [(String,Placement)]
  -> (SetG row -> [ControlPattern]) -> (Stream -> IO ()) -> (SetG row -> IO ()) -> IO (Composition row cell)
newComposition stream initial movements placements render reset metadata = do
  unless (not (null movements) && lanes > 0 &&
          all ((== lanes) . length . movementVoicesG) movements) (fail "Expected equal positive lane counts")
  let names = map movementNameG movements
  unless (all (not . null) names && length names == length (L.nub names)) (fail "Expected distinct movement names")
  mapM_ validateWritten movements
  _ <- either fail pure (windowsG lanes (writtenSetG movements placements Nothing))
  installed <- newInstalledG
  let c = Composition stream installed initial movements placements render reset metadata
      set = writtenSetG movements placements Nothing
      candidates = set : [set {rehearsalG=Just key} | key <- [0..length movements-1]]
  -- Check descriptor bounds before querying potentially oversized spans.
  mapM_ (validateMetadataG c) candidates
  mapM_ (validateMovement c set) [0..length movements-1]
  mapM_ (validateRendered c) candidates
  return c
  where
    lanes = length (movementVoicesG (head movements))
    validateWritten movement = do
      let spec = movementSpecG movement
          Phrase width rows = movementScoreG movement
          names = map (sectionNameG spec) rows
      unless (width > 0 && not (null rows)) (fail "Expected positive section width and sections")
      unless (length names == length (L.nub names) && all (not . null) names)
        (fail "Expected distinct nonempty section names")

laneCountG :: Composition row cell -> Int
laneCountG = length . movementVoicesG . head . movementsG

rewriteComposition :: Composition row cell -> Int -> (SetG row -> ClaimG) -> (SetG row -> IO ())
  -> (SetG row -> Either String (SetG row)) -> (Stream -> IO ()) -> IO ()
rewriteComposition composition key claim =
  rewriteTrackedG (compositionStreamG composition) (installedG composition)
    (laneCountG composition)
    (initialIdentityG composition, writtenSetG (movementsG composition) (writtenPlacementsG composition) (Just key))
    claim (renderScoreG composition)

movementAt :: Composition row cell -> Int -> Either String (Movement row cell)
movementAt c key = case drop key (movementsG c) of
  m:_ | key >= 0 -> Right m
  _ -> Left "Unknown movement"

sectionIndex :: Movement row cell -> String -> Either String Int
sectionIndex movement name = maybe (Left ("Unknown section " ++ name)) Right
  (L.elemIndex name (map (sectionNameG (movementSpecG movement)) rows))
  where Phrase _ rows = movementScoreG movement

ensureMovement :: Int -> SetG row -> Either String (SetG row)
ensureMovement key set
  | maybe True (==key) (rehearsalG set) = Right set
  | otherwise = Left "Hush before rehearsing another movement"

childSection :: Composition row cell -> Int -> String -> [cell] -> IO ()
childSection composition key name cells = do
  movement <- either fail pure (movementAt composition key)
  let spec = movementSpecG movement
  row <- either fail pure (parseSectionG spec name cells)
  _ <- either fail pure (sectionIndex movement name)
  let update set = do
        current <- ensureMovement key set
        next <- replaceRow (sectionNameG spec) name row (scoresG current M.! key)
        let Phrase _ rows = next
        deepseq (map (sectionNameG spec) rows) (Right (current {scoresG = M.insert key next (scoresG current)}))
      validate set = do
        arcs <- editArcs composition set key
        let score = scoresG set M.! key
            voices = movementVoicesG movement ++ [voice | ((j,_),voice) <- M.toList (partsG set), j==key]
        validatePatternsG arcs (rawPatternsG spec row ++ map ($ score) voices)
        validateRendered composition set
  rewriteComposition composition key (const FollowG) validate update (const (return ()))

placementSection :: Composition row cell -> Int -> String -> Placement -> IO ()
placementSection c key name placement = do
  let sameShape (Placement oldKey oldStarts _ oldStagger) (Placement newKey newStarts _ newStagger) =
        oldKey==newKey && map fst oldStarts==map fst newStarts && oldStagger==newStagger
  let update set = do
        let placements = placementsG set
        unless (name `elem` map fst placements) (Left ("Unknown placement " ++ name))
        let previous = head [p | (n,p) <- placements, n==name]
        unless (sameShape previous placement) (Left "Placement edits retain the reference and lane set")
        return set {placementsG = [(n,if n==name then placement else p) | (n,p) <- placements],
                    rehearsalG = Nothing, loopG = Nothing}
      validate set = do
        validateMetadataG c set
        let written = writtenSetG (movementsG c) (placementsG set) Nothing
        mapM_ (\key -> do
          validateMovement c set key
          -- A changed row can hide delayed errors in the original written
          -- columns or voices. Validate both versions over the new span,
          -- reusing the source validation only for the identical Phrase.
          currentName <- stableG (scoresG set M.! key)
          writtenName <- stableG (scoresG written M.! key)
          unless (currentName == writtenName) (validateMovement c written key)
          ) [0..length (movementsG c)-1]
        validateRendered c set
        validateRendered c written
  rewriteComposition c key (\set -> maybe FollowG (const StartG) (rehearsalG set)) validate update (const (return ()))

instrument :: Composition row cell -> Int -> Int -> (Phrase row -> ControlPattern) -> IO ()
instrument composition key i voice = do
  _ <- either fail pure (movementAt composition key)
  unless (i >= 1 && i <= laneCountG composition) (fail "Invalid instrument number")
  rewriteComposition composition key (const (ClaimG i))
    (\set -> do
      arcs <- editArcs composition set key
      validatePatternsG arcs [voice (scoresG set M.! key)]
      validateRendered composition set)
    (\set -> do
      current <- ensureMovement key set
      return current {partsG = M.insert (key,i) voice (partsG current)})
    (const (return ()))

switchLoop :: Composition row cell -> Int -> Maybe Int -> IO ()
switchLoop composition key index = rewriteComposition composition key (const FollowG) (\set -> validateMetadataG composition set >> validateRendered composition set)
  (\set -> if rehearsalG set == Just key then Right (set {loopG = index})
    else Left "Section loops are available only in the current movement rehearsal") (const (return ()))

loopSection :: Composition row cell -> Int -> String -> IO ()
loopSection composition key name = do
  movement <- either fail pure (movementAt composition key)
  either fail (switchLoop composition key . Just) (sectionIndex movement name)

returnToScore :: Composition row cell -> Int -> IO ()
returnToScore composition key = switchLoop composition key Nothing

restoreWritten :: Composition row cell -> Int -> IO ()
restoreWritten composition key = rewriteComposition composition key (const FollowG) (\set -> validateMetadataG composition set >> validateRendered composition set)
  (Right . writtenSetG (movementsG composition) (writtenPlacementsG composition) . rehearsalG) (resetScoreControlsG composition)

hush :: Composition row cell -> IO ()
hush composition = hushTrackedG (compositionStreamG composition) (installedG composition) (resetScoreControlsG composition)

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
