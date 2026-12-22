module Variation where
import Sound.Tidal.Context
import Data.List (nub, sortOn)
import Data.Maybe (listToMaybe, fromMaybe)

-- Bands are in ascending MIDI Y order. X positions span 0..127.
-- Quantisation gives every authored phrase an exact hardware-selectable point.
anchorXsG :: Int -> [Int]
anchorXsG n = [round (127 * fromIntegral i / fromIntegral (max 1 (n-1)) :: Double) | i <- [0..n-1]]

neighboursG :: Double -> [(Int,a)] -> [(Double,a)]
neighboursG _ [] = []
neighboursG x pairs = case span ((<= x) . fromIntegral . fst) pairs of
  ([],(_,a):_) -> [(1,a)]
  (ls,[]) -> [(1,snd (last ls))]
  (ls,(r,b):_) -> let (l,a) = last ls
                      f = (x-fromIntegral l)/fromIntegral (r-l)
                  in filter ((>0) . fst) [(1-f,a),(f,b)]

weightsG :: (Double,Double) -> [(Int,[(Int,a)])] -> [(Double,a)]
weightsG (x,y) bands =
  [(v*h,a) | (v,row) <- neighboursG (coordinate y) bands,
             (h,a) <- neighboursG (coordinate x) row]
  where coordinate p = let v=127*unitG p; n=fromIntegral (round v :: Int) in if abs (v-n)<1e-9 then n else v

-- Weighted choice preserves complete musical events, including chords and
-- non-grid timing. Sampling uses absolute time, so seeks are repeatable.
chooseWeightedG :: Double -> [(Double,a)] -> a
chooseWeightedG r [( _,a)] = a
chooseWeightedG r ((w,a):xs) | r < w = a
                            | otherwise = chooseWeightedG (r-w) xs
chooseWeightedG _ [] = error "empty spatial map"
data Relation = Free | Align | Avoid | Borrow deriving (Show,Eq,Enum)
data Move = Move { xy :: Maybe (Double,Double), densityG :: Double,
                   variationG :: Double, rotationG :: Int, doubles :: Int,
                   relation :: Relation, seedG :: Int } deriving (Show,Eq)
neutral = Move Nothing 1 0 0 0 Free 0

-- Sample once at each integer cycle, even for a query starting mid-cycle.
byCycle :: (Time -> State -> Pattern a) -> Pattern a
byCycle chooseG = splitQueries $ Pattern go Nothing Nothing
  where go st = let t = sam (start (arc st))
                in query (chooseG t (st {arc = Arc t t})) st

sampleG fallback st pat = fromMaybe fallback (value <$> listToMaybe (query pat st))
liveMove :: State -> Move
liveMove st = Move pad (f 1 "density") (f 0 "variation") (i "rotate")
                   (i "multiply") (toEnum (i "relation" `mod` 4)) (i "seed")
  where f d k = sampleG d st (cF d ("groove." ++ k))
        i k = sampleG 0 st (cI 0 ("groove." ++ k))
        pad = if i "pad" == 0 then Nothing else Just (f 0 "x", f 0 "y")

unitG = max 0 . min 1 :: Double -> Double
-- Distinct, repeatable thresholds for each voice and sixteenth.
thresholdG :: Int -> Int -> Int -> Double
thresholdG seed voice step = (fromIntegral (mix `mod` 65536) + 0.5) / 65536
  where k = toInteger seed * 101 + toInteger voice * 37 + toInteger step
        mix = (k*k*7919 + k*31337 + 13007) `mod` 2147483647

type Hits a = [(Time,a)]
hitsG :: Time -> State -> Pattern a -> Hits a
hitsG t st p = [((start w-t)*16,value e) | e <- query p (st {arc=Arc t (t+1)}),
                 Just w <- [whole e], start w == start (part e)]

-- A monophonic lane can borrow timing while retaining its own payload.
editG :: Move -> Int -> Hits a -> [Time] -> Hits a
editG _ _ [] _ = []
editG m _ _ _ | densityG m <= 0 = []
editG m voice original donor = case relation m of
  Free -> moved
  Avoid -> filter ((`notElem` donor) . fst) moved
  Borrow -> moved ++ [(k,defaultHit) | k <- nub donor, k `notElem` map fst moved]
  Align -> if null donor then moved else nubSteps [(nearest k,v) | (k,v) <- moved]
  where
    defaultHit = snd (head original)
    nearest k = let (_,_,j) = minimum [(min (abs (k-u)) (16-abs (k-u)), wrap (u-k),u) | u <- donor] in j
    nubSteps xs = [(j,v) | j <- nub (map fst xs), Just v <- [lookup j xs]]
    wrap u = cyclePos (u/16)*16
    -- New hits use the sixteenth grid, but authored tuplets remain candidates.
    positions = nub ([0..15] ++ map fst original)
    moved = nubSteps [(wrap ((k + 16*j)/factor + fromIntegral (rotationG m)),v)
                     | j <- [0..factor-1], k <- positions, Just v <- [pick k]]
    factor = 2 ^ max 0 (min 3 (doubles m))
    pick k =
      let candidate = lookup k original
          level = maybe 0 (const 1) candidate
          r = thresholdG (seedG m) voice (floor k)
          jitter = unitG (variationG m) * (thresholdG (seedG m+1) voice (floor k) - 0.5)
          strength = level + (densityG m - 1) + jitter
      in if densityG m <= 0 || strength <= r then Nothing
         else Just (fromMaybe defaultHit candidate)

varyG :: (Time -> State -> Move) -> Int -> Pattern a -> Pattern Bool -> Pattern a
varyG settings voice base donor = byCycle $ \t st ->
  let m = settings t st
      hs = hitsG t st base
      repeatOnly = densityG m == 1 && variationG m == 0 && rotationG m == 0 && relation m == Free
      copies = 2 ^ max 0 (min 3 (doubles m))
      result = editG m voice hs (map fst (hitsG t st donor))
  in if repeatOnly then if copies == 1 then base else fastcat (replicate copies base)
     else let factor = fromIntegral copies
              render state = [Event (Context []) (Just w) portion v |
                  (k,v) <- sortOn fst result,
                  let a = t + k/16
                      w = Arc a (min (t+1) (a + 1/(16*factor))),
                  Just portion <- [subArc w (arc state)]]
          in Pattern render Nothing Nothing

-- Match exact onset positions in a reference voice, never sustained tails.
accentG :: (Time -> State -> Double) -> Pattern Bool -> (Double -> ControlPattern -> ControlPattern) -> ControlPattern -> ControlPattern
accentG amount ref applyG p = byCycle $ \t st ->
  let a = amount t st
      keys = map fst (hitsG t st ref)
      match u = (u-t)*16 `elem` keys
  in if a == 0 then p else stack [filterWhen match (applyG a p), filterWhen (not . match) p]

-- Shared controller bank. Integer lanes use musical units so they remain
-- available for ordinary patterned live coding as well as MIDI.
-- Eight ordered voice IDs define the density and factor banks. The remaining
-- roles select the lanes to receive global relation/rotation, displacement
-- and fourth-cycle fill, respectively.
data VoicePolicy = VoicePolicy
  { voiceIdsG :: [Int]
  , relationVoiceG :: Int
  , displacementVoicesG :: [Int]
  , fillVoicesG :: [Int]
  }

controllerVoicesG :: VoicePolicy -> [Int]
controllerVoicesG policy
  | length ids <= 8 && length (nub ids) == length ids = ids
  | otherwise = error "Groove accepts up to eight distinct controller voice IDs"
  where ids = voiceIdsG policy

voiceKeyG :: String -> Int -> String
voiceKeyG key voice = "voice." ++ show voice ++ "." ++ key

sampleFloatG :: Double -> String -> State -> Double
sampleFloatG fallback key st = sampleG fallback st (cF fallback ("groove." ++ key))

sampleIntG :: Int -> String -> State -> Int
sampleIntG fallback key st = sampleG fallback st (cI fallback ("groove." ++ key))

voiceMoveForG :: VoicePolicy -> Int -> Time -> State -> Move
voiceMoveForG policy voice t st = base
  { densityG = if individual == 0 || densityG base == 0 then 0
               else min 2 (densityG base * individual + fill)
  , rotationG = rotationG base + displacement
  , doubles = doubles base + sampleIntG 0 (voiceKeyG "factor" voice) st
  }
  where
    global = liveMove st
    base | voice == relationVoiceG policy = global
         | otherwise = global {rotationG=0,doubles=0,relation=Free}
    individual = sampleFloatG 1 (voiceKeyG "density" voice) st
    displacement = if voice `elem` displacementVoicesG policy then sampleIntG 0 "displace" st else 0
    fill = if voice `elem` fillVoicesG policy && (floor t :: Int) `mod` 4 == 3 then sampleFloatG 0 "fill" st else 0

densityFromCC :: Int -> Double
densityFromCC v | v <= 64 = fromIntegral v / 64
                | otherwise = 1 + fromIntegral (v-64) / 63

densityToCC :: Double -> Int
densityToCC v | v <= 1 = round (max 0 v * 64)
              | otherwise = 64 + round (min 1 (v-1) * 63)

setControlG :: VoicePolicy -> Stream -> Int -> Int -> IO ()
setControlG policy stream i v
  | v < 0 || v > 127 = pure ()
  | i == 0 = float "x" unit >> integer "pad" 1
  | i == 1 = float "y" unit >> integer "pad" 1
  | i == 2 = float "density" (densityFromCC v)
  | i == 3 = float "variation" unit
  | i == 4 = integer "relation" (if v >= 64 then 1 else 0)
  | i == 5 = integer "displace" (round ((densityFromCC v-1)*8))
  | i == 6 = float "fill" unit
  | i == 7 = float "accent" unit
  | i >= 8 && i < 8 + length (controllerVoicesG policy) = float (voiceKeyG "density" (controllerVoicesG policy !! (i-8))) (densityFromCC v)
  | i >= 16 && i < 16 + length (controllerVoicesG policy) = integer (voiceKeyG "factor" (controllerVoicesG policy !! (i-16))) (v `div` 32)
  | i == 24 && v == 127 = resetControlsG policy stream
  | otherwise = pure ()
  where
    float key = streamSetF stream ("groove." ++ key) . pure
    integer key = streamSetI stream ("groove." ++ key) . pure
    unit = fromIntegral v / 127

resetControlsG :: VoicePolicy -> Stream -> IO ()
resetControlsG policy stream = do
  mapM_ integer (["pad","rotate","multiply","relation","seed","displace"] ++ map (voiceKeyG "factor") (controllerVoicesG policy))
  mapM_ float ["x","y","variation","accent","fill"]
  mapM_ (\key -> streamSetF stream ("groove." ++ key) 1) ("density":map (voiceKeyG "density") (controllerVoicesG policy))
  where integer key = streamSetI stream ("groove." ++ key) 0
        float key = streamSetF stream ("groove." ++ key) 0

controlValuesG :: VoicePolicy -> Time -> State -> [Int]
controlValuesG policy t state =
  [ unit "x", unit "y", density "density", unit "variation"
  , if (integer "relation") == 1 then 127 else 0
  , densityToCC (1 + fromIntegral (integer "displace")/8)
  , unit "fill", unit "accent"
  ] ++ pad 64 (map (density . voiceKeyG "density") (controllerVoicesG policy))
    ++ pad 0 (map ((\i -> 32 * max 0 (min 3 i)) . integer . voiceKeyG "factor") (controllerVoicesG policy))
  where pad v xs = take 8 (xs ++ repeat v)
        st = state {arc=Arc (sam t) (sam t)}
        unit key = round (127 * unitG (sampleFloatG 0 key st))
        density key = densityToCC (sampleFloatG 1 key st)
        integer key = sampleIntG 0 key st
