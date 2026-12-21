{-# LANGUAGE OverloadedStrings #-}
import Data.String (fromString)
import Groove
import Sound.Tidal.Context
import Control.Concurrent
import qualified Data.Map.Strict as M
import Control.Exception (evaluate)
import System.CPUTime

check msg ok = if ok then putStrLn ("PASS " ++ msg) else error msg
demo soundName = controlled (cF 1 "g.level") (cI 0 "g.pitch") (s soundName)
main = do
  t <- startStream defaultConfig{cCtrlListen=False,cEnableLink=False,cVerbose=False} []
  let ids = ["1","2","3","4"]
      names = ["bd*4","sn*4","hh*4","cp*4"]
      readTracks = do
        ps <- readMVar (sPMapMV t)
        vs <- readMVar (sStateMV t)
        return [map ((M.filterWithKey (\k _ -> elem k ["s","gain","n"])) . value) (query (psPattern (ps M.! i)) (State (Arc 7 8) vs)) | i <- ids]
      expected ns g' n' = [map value (queryArc (controlled g' n' (s name)) (Arc 7 8)) | name <- ns]
  mapM_ (uncurry (streamReplace t)) (zip (map fromString ids) (map demo names))
  a <- streamGetnow t
  threadDelay 200000
  b <- streamGetnow t
  check "clock advances without targets" (b>a && null (sCxs t))
  orig <- readTracks
  check "four installed" (orig == expected names 1 0)
  setF t "g.level" "0.2 0.8"
  setI t "g.pitch" "2 4 6 8"
  after <- readTracks
  check "patterned shared controls" (after == expected names "0.2 0.8" "2 4 6 8")
  streamReplace t "2" (demo "oh*4")
  replaced <- readTracks
  check "replace only second" (replaced == expected ["bd*4","oh*4","hh*4","cp*4"] "0.2 0.8" "2 4 6 8")
  setF t "g.level" 1
  setI t "g.pitch" 0
  final <- readTracks
  check "reset" (final == expected ["bd*4","oh*4","hh*4","cp*4"] 1 0)
  let p = lane (Phrase 2 ["<bd sn>","<hh cp>"]) id :: Pattern String
  check "phase and seek" (map (value . head . queryArc p . (\i -> Arc i (i+1))) [7,0,2,5,7] == ["cp","bd","hh","sn","cp"])
  vs <- readMVar (sStateMV t)
  let bench pat = do
        begin <- getCPUTime
        count <- evaluate (sum [sum [length (show (value e)) | e <- query pat (State (Arc i (i+1)) vs)] | i <- [0..999]])
        end <- getCPUTime
        print (count, fromIntegral (end-begin)/1e9 :: Double)
  putStrLn "Warmup, then static and dynamic (forced characters, CPU ms per 1000 cycles)"
  bench (demo "bd*4")
  bench (controlled 1 0 (s "bd*4"))
  bench (demo "bd*4")
