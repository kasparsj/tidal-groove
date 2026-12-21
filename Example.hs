{-# LANGUAGE OverloadedStrings #-}
import Groove
import Variation
import Sound.Tidal.Context
import Data.List (sort)

main = do
  let phrase = Phrase 4 [("bd*4","~ sn"), ("bd*2","sn*4")] :: Phrase (Pattern String, Pattern String)
      base = lane phrase snd
      anchors = [(0,[(0,base),(127,"sn*4")]),(127,[(0,"sn*2"),(127,"~ sn ~ sn")])]
      render m = byCycle $ \t _ -> let chosen = maybe base (chooseWeightedG (thresholdG (seedG m) 2 (floor t)) . flip weightsG anchors) (xy m)
                                    in varyG (\_ _ -> m) 2 chosen silence
      showHits m = print (sort [(start (part e),value e) | e <- queryArc (render m) (Arc 0 1)])
  mapM_ showHits [neutral,neutral{xy=Just (0.65,0)},neutral{rotationG=2,doubles=1}]
