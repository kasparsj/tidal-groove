{-# LANGUAGE ExistentialQuantification, MultiParamTypeClasses, FlexibleInstances, TypeFamilies #-}
module Runtime
  ( Runtime, CandidateToken, Committed, Handle, Placement, SectionAction
  , newRuntime, stopRuntime, beginCandidate, activate, handle
  , inMovement, section, instrument, at, stagger, only
  , loopSection, returnToScore, restoreWritten, hush
  , defaultPolicyG, plainFinishG, firstFollowG
  , gf, gi, padG, resetG, morphG, sweepG, alignG, spinG, accentsG, improvG
  , positionG, viewG, readGState, seekCycle, startControlBridgeG
  , composition, committedOf, projection, Projection(..), writtenPatterns, rehearsalPatterns, showAnchorsG
  ) where

import Sound.Tidal.Context hiding (mask)
import qualified Performance as P
import qualified Arrangement as A
import qualified TimelinePublisher as TP
import Variation (VoicePolicy(..), controllerVoicesG, resetControlsG)
import Groove (Phrase(..))
import qualified ControlBridge
import qualified Control.Concurrent as CC
import Control.Exception (mask, finally)
import Control.Monad (unless, forM_)
import Data.Char (ord)
import qualified Data.List as L
import qualified Data.Map.Strict as M

type PolicyFn = A.Arrangement -> [[A.Window]] -> Bool -> A.Policy
type FinishFn = A.Arrangement -> (Time -> State -> Int -> (Int,Int,Bool))
              -> (Int -> ControlPattern) -> Int -> ControlPattern
type FollowFn = A.Arrangement -> (Time -> Int -> Int) -> Time -> Int

defaultPolicyG :: PolicyFn
defaultPolicyG _ _ _ = A.Policy (\_ _ _ -> False) (const id) (\_ _ -> False) (\_ _ _ _ -> False) (\_ _ p -> p)
plainFinishG :: FinishFn
plainFinishG _ _ source = source
firstFollowG :: FollowFn
firstFollowG _ schedule t = schedule t 1

data RuntimeState = RuntimeState Integer (Maybe Active)
data Runtime = Runtime Stream (CC.MVar RuntimeState) TP.Publisher P.StreamIdentity
data CandidateToken = CandidateToken (CC.MVar RuntimeState) Integer
data Active = forall row cell. Active (Committed row cell)
data Projection row = Projection
  { arrangementFor :: P.SetG row -> A.Arrangement
  , scheduleFor :: P.SetG row -> Time -> Int -> Int
  , sourceFor :: P.SetG row -> Int -> ControlPattern
  , positionsFor :: P.SetG row -> Time -> State -> Int -> (Int,Int,Bool)
  , followFor :: P.SetG row -> Time -> (Int,Int)
  , windowsFor :: P.SetG row -> Int -> [(Int,Int,String)]
  , runsFor :: P.SetG row -> [[(Int,Int,Int)]]
  , transportFor :: P.SetG row -> (TP.Descriptor,Maybe (Int,Int))
  }
data Committed row cell = Committed Runtime Integer (P.Composition row cell) VoicePolicy
  (Projection row)
  (P.SetG row -> Time -> ValueMap -> PlayMap -> PlayMap -> TP.Frame)
  (P.SetG row -> (TP.Descriptor,Maybe (Int,Int)))
data Handle row cell = Handle (Committed row cell) Int
data Placement = Placement (CC.MVar RuntimeState) Integer P.Placement

runtimeCell :: Runtime -> CC.MVar RuntimeState
runtimeCell (Runtime _ cell _ _) = cell

newRuntime :: Stream -> IO Runtime
newRuntime stream = do
  cell <- CC.newMVar (RuntimeState 0 Nothing)
  publisher <- TP.newPublisher
  stock <- P.identityG stream
  let runtime = Runtime stream cell publisher stock
      acquire use = mask $ \restore -> do
        current <- CC.tryTakeMVar cell
        case current of
          Nothing -> return False
          Just state@(RuntimeState _ active) ->
            restore (case active of
              Nothing -> use Nothing >> return True
              Just (Active (Committed _ _ comp voices _ frame transport)) ->
                TP.withPublicationG (P.installedG comp) frame transport (TP.applyControlsG voices) use)
            `finally` CC.putMVar cell state
  TP.startPublisher publisher stream stream acquire
  return runtime

stopRuntime :: Runtime -> IO ()
stopRuntime (Runtime _ _ publisher _) = TP.stopPublisher publisher

beginCandidate :: Runtime -> IO CandidateToken
beginCandidate runtime = CC.modifyMVar (runtimeCell runtime) $ \(RuntimeState n active) ->
  return (RuntimeState (n+1) active,CandidateToken (runtimeCell runtime) (n+1))

composition :: Committed row cell -> P.Composition row cell
composition (Committed _ _ comp _ _ _ _) = comp

projection :: Committed row cell -> Projection row
projection (Committed _ _ _ _ proj _ _) = proj

writtenPatterns :: Committed row cell -> [ControlPattern]
writtenPatterns committed = let comp = composition committed
  in P.renderScoreG comp (P.writtenSetG (P.movementsG comp) (P.writtenPlacementsG comp) Nothing)

rehearsalPatterns :: Handle row cell -> [ControlPattern]
rehearsalPatterns (Handle committed key) = let comp = composition committed
  in P.renderScoreG comp (P.writtenSetG (P.movementsG comp) (P.writtenPlacementsG comp) (Just key))

activate :: Runtime -> CandidateToken -> [P.Movement row cell] -> [(String,P.Placement)]
  -> String -> [String] -> VoicePolicy -> PolicyFn -> FinishFn -> FollowFn -> IO (Committed row cell)
activate runtime@(Runtime stream cell _ stock) (CandidateToken owner token) movements placements title laneNames voices policy finish follow =
  CC.modifyMVar cell $ \(RuntimeState n active) -> do
    unless (owner==cell && token==n) (fail "Stale score candidate")
    case active of
      Nothing -> return ()
      Just (Active c) -> do
        installed <- CC.readMVar (P.installedG (composition c))
        unless (maybe True (const False) installed) (fail "Hush before opening another score")
    current <- P.identityG stream
    unless (snd current==snd stock) (fail "Restore the stock global transform with all id before opening a score")
    let numLanes = length laneNames
        ids = controllerVoicesG voices
        shape = map P.movementNameG movements
        references = [key | (_,P.Placement key _ _ _) <- placements]
    unless (not (null title) && numLanes>0 && numLanes<=16 &&
            all (not . null) laneNames && length shape==length placements &&
            map fst placements==shape && references==[0..length shape-1] &&
            all ((==numLanes) . length . P.movementVoicesG) movements &&
            all (\i -> i>=1 && i<=numLanes) (ids ++ relationVoiceG voices : displacementVoicesG voices ++ fillVoicesG voices))
       (fail "Invalid composition names, placements, lanes or control policy")
    let windowsForG set = either error id (P.windowsG numLanes set)
        bands = [A.Band (P.movementNameG m) (P.movementYG m) width (map (P.sectionNameG (P.movementSpecG m)) rows)
                      (map ($ score) (P.movementVoicesG m)) |
                  m <- movements, let score@(Phrase width rows) = P.movementScoreG m]
        arrangementG set = ar where
          ar = either error id (A.arrangement bands ws (policy ar ws (maybe False (const True) (P.rehearsalG set))))
          ws = windowsForG set
        schedule set = P.scheduleG (arrangementG set) set
        replacementMap set = M.fromList [((key,i), A.Composed (voice (P.scoresG set M.! key))) |
          (key,m) <- zip [0..] movements, (i,voice) <- zip [1..] (P.effectiveVoices key (P.movementVoicesG m) set)]
        render set =
          let ar = arrangementG set
              sched = P.scheduleG ar set
              replacements = replacementMap set
              source = A.mappedLaneWith ar replacements sched
              positions = A.positionsWith ar replacements sched
          in [finish ar positions source i # orbit (pure (i-1)) | i <- [1..numLanes]]
        source set = A.mappedLaneWith (arrangementG set) (replacementMap set) (schedule set)
        positions set = A.positionsWith (arrangementG set) (replacementMap set) (schedule set)
        -- Use only checked integer sample times. Repeating transport wraps
        -- to its finite period; finite scores outside their checked domain
        -- follow the first anchor without calling the artist callback.
        pointWith set ar sched t =
          let (TP.Descriptor _ duration repeating _ _,_) = transport set
              k = floor t :: Integer
              n = toInteger duration
              sample = if repeating then k `mod` n else k
              anchors = A.anchors ar
              index = if not repeating && (k < -1 || k > n) then -1 else follow ar sched (fromInteger sample)
          in case drop (max 0 index) anchors of
              (_,x,y):_ -> (x,y)
              [] -> (0,0)
        followPoint set = let ar = arrangementG set in pointWith set ar (P.scheduleG ar set)
        labels = ["X","Y","Density","Variation","Align","Shift","Fills","Accent"] ++
          [name ++ " " ++ label |
            label <- ["Density","Factor"],
            name <- take 8 ([laneNames !! (i-1) | i <- ids] ++ repeat "Unused")]
        rehearsalInfo key = let m = movements !! key; Phrase width rows = P.movementScoreG m
                            in (P.movementNameG m,round width,length rows)
        transport set = (TP.Descriptor name duration repeating laneNames labels, do
          key <- P.rehearsalG set
          k <- P.loopG set
          let (_,width,_) = rehearsalInfo key
          return (width*k,width))
          where (name,duration,repeating) = case P.rehearsalG set of
                  Just key -> let (nm,width,count) = rehearsalInfo key in (nm,width*count,True)
                  Nothing -> (title,maximum (0:[b | windows <- windowsForG set,A.Window _ b _ <- windows]),False)
        scheduledWindows set i = [(a,b,P.movementNameG (movements !! key)) |
                                A.Window a b key <- windowsForG set !! (i-1)]
        runsWith sched windows = map runs [1..numLanes]
          where runs i = [(fst (head xs),fst (last xs)+1,k) |
                    xs <- L.groupBy (\x y -> snd x == snd y)
                      [(t,sched (fromIntegral t) i) |
                       t <- [0..maximum (0:[b | (_,b,_) <- windows i])-1]],
                    let k = snd (head xs), k >= 0]
        runsFor set = runsWith (schedule set) (scheduledWindows set)
        rehearsalRuns ar key = [(a,a+width,A.scheduledBand ar key (fromIntegral a)) |
          let (_,width,count) = rehearsalInfo key, a <- take count [0,width..]]
        validLabel value = not (null value) && all ((>=32) . ord) value &&
          sum [if ord c > 65535 then 2 else 1 | c <- value] <= (256 :: Int)
        metadata set = do
          let ar = arrangementG set
              sched = P.scheduleG ar set
              anchors = A.anchors ar
              (TP.Descriptor nm duration repeating lanes controlLabels,loop) = transport set
              windows i = case P.rehearsalG set of
                Just key -> [(a,b,P.movementNameG (movements !! key)) | (a,b,_) <- rehearsalRuns ar key]
                Nothing -> scheduledWindows set i
              runs = maybe (runsWith sched windows) (\key -> replicate numLanes (rehearsalRuns ar key)) (P.rehearsalG set)
              midi v = v>=0 && v<=127
              validAnchor (name,x,y) = validLabel name && midi x && midi y
              anchorCount = length anchors
              validIndex x = x>=(-1) && x<anchorCount
              coords = [(x,y) | (_,x,y)<-anchors]
              checkRuns ws rs = consume ws rs
                where consume [] rest = null rest
                      consume ((a,b,name):more) rest = validLabel name && a>=0 && a<b && b<=duration && cover a b rest
                        where cover cursor end remaining | cursor==end = consume more remaining
                              cover cursor end ((start,stop,key):remaining) =
                                start==cursor && stop>start && stop<=end && key>=0 && key<anchorCount && cover stop end remaining
                              cover _ _ [] = False
              validLoop = case loop of
                Nothing -> True
                Just (origin,width) -> repeating && origin>=0 && width>0 && origin+width<=duration &&
                  all (any (\(a,b,_) -> a==origin && b==origin+width) . windows) [1..numLanes]
          unless (duration>0 && duration<=100000 && validLabel nm &&
                  all validLabel (lanes ++ controlLabels) && length controlLabels>=2 && length controlLabels<=128 &&
                  anchorCount>0 && anchorCount<=1024 && all validAnchor anchors && length (L.nub coords)==anchorCount &&
                  validLoop && length runs==numLanes && sum (map length runs)<=4096 &&
                  and (zipWith (\i -> checkRuns (windows i)) [1..numLanes] runs))
            (fail "Invalid arrangement publication metadata")
          forM_ [-1..duration] $ \cycle -> do
            let t = fromIntegral cycle
                index = follow ar sched t
                values = P.feedbackG voices (pointWith set ar sched) t (State (Arc t t) M.empty)
            unless (validIndex index && length values==length controlLabels && all midi values)
              (fail "Invalid arrangement follow index or feedback")
    comp <- P.newComposition stream stock movements placements render (resetControlsG voices) metadata
    after <- P.identityG stream
    unless (snd after==snd stock) (fail "Global transform changed during score validation")
    let frame set =
          let ar = arrangementG set
              sched = P.scheduleG ar set
              replacements = replacementMap set
              runs = maybe (runsWith sched windows) (\key -> replicate numLanes (rehearsalRuns ar key)) (P.rehearsalG set)
              windows i = case P.rehearsalG set of
                Just key -> [(a,b,P.movementNameG (movements !! key)) | (a,b,_) <- rehearsalRuns ar key]
                Nothing -> scheduledWindows set i
          in TP.compositionFrameG voices (pointWith set ar sched) (A.positionsWith ar replacements sched)
               (P.writtenReference comp set) windows (A.anchors ar) runs (transport set)
        proj = Projection arrangementG schedule source positions followPoint scheduledWindows runsFor transport
        result = Committed runtime token comp voices proj frame transport
    return (RuntimeState (n+1) (Just (Active result)),result)

handle :: Committed row cell -> Int -> Handle row cell
handle = Handle

committedOf :: Handle row cell -> Committed row cell
committedOf (Handle c _) = c

inMovement :: Handle row cell -> (Handle row cell -> IO ()) -> IO ()
inMovement h action = action h

withHandle :: Runtime -> Handle row cell -> (P.Composition row cell -> Int -> IO ()) -> IO ()
withHandle runtime (Handle c@(Committed owner generation _ _ _ _ _) key) action =
  CC.withMVar (runtimeCell runtime) $ \(RuntimeState _ active) -> do
    unless (runtimeCell runtime==runtimeCell owner && current generation active) (fail "Stale movement handle")
    action (composition c) key
  where current n (Just (Active (Committed _ k _ _ _ _ _))) = n==k
        current _ Nothing = False

class SectionAction value action where
  section :: Runtime -> String -> value -> action
instance SectionAction [cell] (Handle row cell -> IO ()) where
  section runtime name cells h = withHandle runtime h (\comp key -> P.childSection comp key name cells)
instance (result ~ ()) => SectionAction Placement (IO result) where
  section runtime name (Placement owner generation value@(P.Placement key _ _ _)) =
    CC.withMVar (runtimeCell runtime) $ \(RuntimeState _ active) -> case active of
      Just (Active (Committed _ k comp _ _ _ _)) | generation==k && owner==runtimeCell runtime ->
        P.placementSection comp key name value
      _ -> fail "Stale placement handle"

place :: (Int -> P.Placement) -> Handle row cell -> Placement
place fn (Handle (Committed runtime generation _ _ _ _ _) key) =
  Placement (runtimeCell runtime) generation (fn key)
at :: Int -> Handle row cell -> Placement
at t = place (P.at t)
stagger :: [Int] -> Int -> Handle row cell -> Placement
stagger starts end = place (P.stagger starts end)
only :: Int -> Int -> Int -> Handle row cell -> Placement
only i start end = place (P.only i start end)

instrument :: Int -> (Phrase row -> ControlPattern) -> Handle row cell -> IO ()
instrument i voice h@(Handle (Committed runtime _ _ _ _ _ _) _) =
  withHandle runtime h (\comp key -> P.instrument comp key i voice)
loopSection :: String -> Handle row cell -> IO ()
loopSection name h@(Handle (Committed runtime _ _ _ _ _ _) _) =
  withHandle runtime h (\comp key -> P.loopSection comp key name)
returnToScore :: Handle row cell -> IO ()
returnToScore h@(Handle (Committed runtime _ _ _ _ _ _) _) = withHandle runtime h P.returnToScore
restoreWritten :: Handle row cell -> IO ()
restoreWritten h@(Handle (Committed runtime _ _ _ _ _ _) _) = withHandle runtime h P.restoreWritten

hush :: Runtime -> IO ()
hush (Runtime stream cell _ _) = CC.withMVar cell $ \(RuntimeState _ active) -> case active of
  Nothing -> streamHush stream
  Just (Active c) -> P.hush (composition c)

withPolicy :: Runtime -> (VoicePolicy -> Stream -> IO ()) -> IO ()
withPolicy (Runtime stream cell _ _) action = CC.withMVar cell $ \(RuntimeState _ active) -> case active of
  Nothing -> return ()
  Just (Active (Committed _ _ _ voices _ _ _)) -> action voices stream

gf :: Runtime -> String -> Pattern Double -> IO ()
gf runtime k p = withPolicy runtime (\_ stream -> P.gfG stream k p)
gi :: Runtime -> String -> Pattern Int -> IO ()
gi runtime k p = withPolicy runtime (\_ stream -> P.giG stream k p)
padG :: Runtime -> Pattern Double -> Pattern Double -> IO ()
padG runtime x y = withPolicy runtime (\_ stream -> P.padG stream x y)
resetG, morphG, sweepG, alignG, spinG, accentsG, improvG :: Runtime -> IO ()
resetG runtime = withPolicy runtime resetControlsG
morphG runtime = withPolicy runtime P.morphG
sweepG runtime = withPolicy runtime P.sweepG
alignG runtime = withPolicy runtime P.alignG
spinG runtime = withPolicy runtime P.spinG
accentsG runtime = withPolicy runtime P.accentsG
improvG runtime = withPolicy runtime P.improvG
positionG :: Runtime -> IO ()
positionG (Runtime stream _ _ _) = P.positionG stream
readGState :: Runtime -> IO ValueMap
readGState (Runtime stream _ _ _) = P.readGState stream
seekCycle :: Runtime -> Time -> IO ()
seekCycle (Runtime stream _ _ _) = streamSetCycle stream
viewG :: Handle row cell -> Time -> IO ()
viewG h@(Handle (Committed runtime _ _ _ _ _ _) _) t =
  withHandle runtime h (\comp _ -> P.viewG (P.compositionStreamG comp) (rehearsalPatterns h) t)

startControlBridgeG :: Runtime -> Int -> Int -> IO (IO ())
startControlBridgeG (Runtime stream cell _ _) = ControlBridge.openBridgeG feedback apply stream
  where feedback t state = CC.withMVar cell $ \(RuntimeState _ active) -> case active of
          Nothing -> return (replicate 24 0)
          Just (Active (Committed _ _ comp voices proj _ _)) -> do
            let follow = followFor proj
            point <- P.currentFollow comp (follow (P.writtenSetG (P.movementsG comp) (P.writtenPlacementsG comp) Nothing)) follow
            return (P.feedbackG voices point t state)
        apply target i v = CC.withMVar cell $ \(RuntimeState _ active) -> case active of
          Nothing -> return ()
          Just (Active (Committed _ _ comp voices proj _ _)) -> do
            let follow = followFor proj
            point <- P.currentFollow comp (follow (P.writtenSetG (P.movementsG comp) (P.writtenPlacementsG comp) Nothing)) follow
            P.setFollowControlG voices point target i v

showAnchorsG :: Handle row cell -> IO ()
showAnchorsG h@(Handle c@(Committed runtime _ _ _ _ _ _) _) =
  withHandle runtime h $ \comp _ ->
    print (A.anchors (arrangementFor (projection c) (P.writtenSetG (P.movementsG comp) (P.writtenPlacementsG comp) Nothing)))
