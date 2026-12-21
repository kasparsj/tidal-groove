module Arrangement
  ( Band(..), Window(..), Policy(..), Arrangement, arrangement, Replacement(..)
  , bandBases, anchors, anchorMetadata, scheduledBand, scheduled
  , anchorBand, anchorPattern, selection, effective, positions, positionsWith, mappedLane, mappedLaneWith
  ) where

import Sound.Tidal.Context hiding (n, offset)
import Variation
import Data.Ratio (denominator)
import qualified Data.List as L
import qualified Data.Map.Strict as M

-- Each band describes the cycle width and labels of its authored rows.
-- Patterns are the complete, periodically repeating material for each track.
data Band = Band
  { bandName :: String
  , bandY :: Int
  , bandWidth :: Time
  , rowNames :: [String]
  , trackPatterns :: [ControlPattern]
  }

-- Schedule intervals are half-open, and band indices are zero-based.
data Window = Window Int Int Int

data Policy = Policy
  { protect :: Time -> Int -> Int -> Bool
  , constrainPad :: Int -> (Double, Double) -> (Double, Double)
  , padConstrained :: Int -> (Double, Double) -> Bool
  , editSelected :: Int -> Int -> Time -> State -> Bool
  , editPattern :: Int -> Int -> ControlPattern -> ControlPattern
  }

data Arrangement = Arrangement [Band] [[Window]] Policy

-- Tracks are numbered from one. Windows may leave gaps or omit bands.
-- Require distinct MIDI anchors and reject malformed pattern/window shapes.
arrangement :: [Band] -> [[Window]] -> Policy -> Either String Arrangement
arrangement bands windows policy
  | null bands || null windows = Left "empty arrangement"
  | any invalidBand bands = Left "invalid band width, rows, or track count"
  | not (strictlyAscending ys) || any (\y -> y < 0 || y > 127) ys =
      Left "band Y coordinates must ascend within 0..127"
  | any invalidTrack windows = Left "invalid or overlapping track windows"
  | otherwise = Right (Arrangement bands windows policy)
  where
    ys = map bandY bands
    strictlyAscending xs = and (zipWith (<) xs (drop 1 xs))
    -- The renderer holds one anchor key for an entire cycle.
    invalidBand b = bandWidth b <= 0 || denominator (bandWidth b) /= 1
      || null (rowNames b)
      || length (rowNames b) > 128 || length (trackPatterns b) /= length windows
    invalidTrack ws = any invalidWindow ws
      || or (zipWith (\(Window _ b _) (Window c _ _) -> b > c) ws (drop 1 ws))
    invalidWindow (Window a b j) = a >= b || j < 0 || j >= length bands

bandBases :: Arrangement -> [Int]
bandBases (Arrangement bands _ _) = init (scanl (+) 0 (map (length . rowNames) bands))

indexedBands :: Arrangement -> [(Int,[(Int,Int)])]
indexedBands ar@(Arrangement bands _ _) =
  [(bandY b,zip (anchorXsG n) [base..base+n-1]) |
      (b,base) <- zip bands (bandBases ar), let n = length (rowNames b)]

anchors :: Arrangement -> [(String,Int,Int)]
anchors (Arrangement bands _ _) =
  [(bandName b ++ " / " ++ name,x,bandY b) | b <- bands,
    (name,x) <- zip (rowNames b) (anchorXsG (length (rowNames b)))]

anchorMetadata :: Arrangement -> [(Int,Time,Int,Int)]
anchorMetadata (Arrangement bands _ _) =
  [(j,bandWidth b,n,k) | (j,b) <- zip [0..] bands,
    let n = length (rowNames b), k <- [0..n-1]]

scheduledBand :: Arrangement -> Int -> Time -> Int
scheduledBand ar@(Arrangement bands _ _) j t =
  let b = bands !! j
  in bandBases ar !! j + floor (t / bandWidth b) `mod` length (rowNames b)

scheduled :: Arrangement -> Time -> Int -> Int
scheduled ar@(Arrangement _ windows _) t i =
  case [j | Window a b j <- windows !! (i-1), t >= fromIntegral a && t < fromIntegral b] of
    [j] -> scheduledBand ar j t
    _ -> -1

anchorBand :: Arrangement -> Int -> Int
anchorBand ar a = let (j,_,_,_) = anchorMetadata ar !! a in j

anchorKey :: Arrangement -> Int -> Time -> (Int,Time)
anchorKey ar a t =
  let (j,width,n,k) = anchorMetadata ar !! a
  in (j,(fromIntegral k-fromIntegral (floor (t/width) `mod` n))*width)

trackPattern :: Arrangement -> Int -> Int -> ControlPattern
trackPattern (Arrangement bands _ _) j i = trackPatterns (bands !! j) !! (i-1)

-- Composed material retains the rest rules of the score. A voice override
-- explicitly opens rests to improvisation.
data Replacement = Composed ControlPattern | Override ControlPattern

replacementPattern :: Replacement -> ControlPattern
replacementPattern (Composed p) = p
replacementPattern (Override p) = p

data EditMode = Written | Protected | SelectedEdit deriving Eq

-- Offsets shift the musical phrase; live control patterns retain current time.
atKey :: Arrangement -> (Int,Time) -> Int -> EditMode -> Maybe ControlPattern -> ControlPattern
atKey ar@(Arrangement _ _ policy) (pass,offset) i mode replacement = Pattern render Nothing Nothing
  where
    render st = query (rotL offset rendered)
      (st {controls=M.map shiftControl (if mode==Protected
        then M.filterWithKey (\k _ -> not ("groove." `L.isPrefixOf` k)) (controls st)
        else controls st)})
    shiftControl (VPattern p) = VPattern (rotR offset p)
    shiftControl v = v
    raw = maybe (trackPattern ar pass i) id replacement
    rendered = if mode==SelectedEdit then editPattern policy pass i raw else raw

anchorPattern :: Arrangement -> Int -> Int -> Time -> ControlPattern
anchorPattern ar a i t = atKey ar (anchorKey ar a t) i Written Nothing

selection :: Arrangement -> Time -> State -> Int -> Int -> Int
selection ar@(Arrangement _ _ policy) t st i a = case xy move of
  Nothing -> a
  Just point -> chooseWeightedG (thresholdG (seedG move) i (floor t))
    (weightsG (constrainPad policy a point) (indexedBands ar))
  where move = liveMove st

-- Check the scheduled anchor, including when its phase is shifted by a loop.
-- A composed rest remains held even when another anchor has active events.
scheduledHas :: Arrangement -> M.Map (Int,Int) Replacement -> Time -> State -> Int -> Int -> Bool
scheduledHas ar replacements t st i a =
  case M.lookup (anchorBand ar a,i) replacements of
    Just (Override _) -> True
    replacement -> not (null (hitsG t (st {controls=M.empty})
      (atKey ar (anchorKey ar a t) i Written (replacementPattern <$> replacement))))

-- Use one eligibility rule for rendering and its reported positions.
held :: Arrangement -> M.Map (Int,Int) Replacement -> Time -> State -> Int -> Int -> Bool
held ar@(Arrangement _ _ policy) replacements t st i a =
  a < 0 || protect policy t i a || not (scheduledHas ar replacements t st i a)

effective :: Arrangement -> Time -> State -> Int -> Int -> Int
effective ar = effectiveWith ar M.empty

effectiveWith :: Arrangement -> M.Map (Int,Int) Replacement -> Time -> State -> Int -> Int -> Int
effectiveWith ar replacements t st i a
  | held ar replacements t st i a = a
  | otherwise = selection ar t st i a

positions :: Arrangement -> Time -> State -> Int -> (Int,Int,Bool)
positions ar = positionsWith ar M.empty (scheduled ar)

positionsWith :: Arrangement -> M.Map (Int,Int) Replacement -> (Time -> Int -> Int)
  -> Time -> State -> Int -> (Int,Int,Bool)
positionsWith ar@(Arrangement _ _ policy) replacements schedule t st i =
  let a = schedule (sam t) i
      st' = st {arc=Arc (sam t) (sam t)}
      constrained = a>=0 && maybe False (padConstrained policy a) (xy (liveMove st'))
  in (a,effectiveWith ar replacements (sam t) st' i a,constrained || held ar replacements (sam t) st' i a)

-- Group adjacent cycles that resolve to the same pass and phase shift.
-- This keeps original event parts intact across stable selection.
mappedLane :: Arrangement -> (Time -> Int -> Int) -> Int -> ControlPattern
mappedLane ar = mappedLaneWith ar M.empty

-- Replacements apply only inside their authored band and only while the
-- written schedule permits editing. Include eligibility in the grouping key
-- even when XY selects the same anchor across a schedule boundary.
mappedLaneWith :: Arrangement -> M.Map (Int,Int) Replacement -> (Time -> Int -> Int) -> Int -> ControlPattern
mappedLaneWith ar@(Arrangement _ _ policy) replacements schedule i = Pattern (\st -> concatMap (render st) (groups st)) Nothing Nothing
  where
    groups st = L.groupBy (\(_,k) (_,l)->k==l)
      [(t,key t st) | t<-[sam (start (arc st))..sam (stop (arc st))],t<stop (arc st)]
    key t st = let sample=st {arc=Arc t t}; a=schedule t i; b=effectiveWith ar replacements t sample i a
                   -- Hold the entire written query during protected cycles.
                   -- Effects such as iter and stut can sample adjacent cycles.
                   mode | held ar replacements t sample i a = Protected
                        | editSelected policy (anchorBand ar b) i t sample = SelectedEdit
                        | otherwise = Written
               in if a<0 then (-1,0,Written,False) else
                      let (pass,offset)=anchorKey ar b t
                          eligible=not (protect policy t i a) && anchorBand ar a==pass && M.member (pass,i) replacements
                      in (pass,offset,mode,eligible)
    render st group = let (pass,offset,mode,eligible)=snd (head group)
                          a=fst (head group); b=fst (last group)+1
                      in if pass<0 then [] else case subArc (arc st) (Arc a b) of
                           Just part' -> query (atKey ar (pass,offset) i mode (if eligible then replacementPattern <$> M.lookup (pass,i) replacements else Nothing)) (st {arc=part'})
                           _ -> []
