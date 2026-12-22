{-# LANGUAGE OverloadedStrings #-}
import TimelinePublisher
import Sound.Tidal.Context hiding (when)
import qualified Performance as P
import qualified Control.Concurrent as CC
import Control.Exception (bracket, finally, try, IOException, mask_, onException)
import Control.Monad (unless, when, forM_, filterM)
import GHC.Conc (listThreads, threadStatus, ThreadStatus(..))
import GHC.Clock (getMonotonicTimeNSec)
import Data.IORef
import qualified Data.ByteString.Char8 as B
import qualified System.Directory as D
import System.FilePath ((</>))
import System.Posix.Process (getProcessID)
import System.Posix.Files (setFileMode, createLink, getSymbolicLinkStatus, linkCount)
import System.Environment (setEnv, getEnv, lookupEnv)
import System.IO.Error (catchIOError)
import System.IO.Unsafe (unsafePerformIO)
import System.Timeout (timeout)
import System.Posix.Temp (mkdtemp)

check label ok = unless ok (fail label)

descriptor = Descriptor "Synthetic" 13 True ["Low","High"] ["X","Y"]

waitFor label predicate = go (80 :: Int)
  where go 0 = fail label
        go n = do
          ok <- predicate
          unless ok (CC.threadDelay 50000 >> go (n-1))

-- Test-only one-shot barrier at frame evaluation, after the publisher has
-- chosen its capability epoch. The production frame callback stays pure.
{-# NOINLINE gateFrame #-}
gateFrame :: IORef (Maybe (CC.MVar (),CC.MVar ())) -> Time -> Frame -> Frame
gateFrame gate now frame = unsafePerformIO $ do
  now `seq` return ()
  ready <- atomicModifyIORef' gate (\waiting -> (Nothing,waiting))
  forM_ ready $ \(entered,resume) -> CC.putMVar entered () >> CC.takeMVar resume
  return frame

main :: IO ()
main = do
  let loop = Just (3,5)
  check "loop phase" (localCycle descriptor loop (11/2)==Just (7/2))
  check "loop wraps" (localCycle descriptor loop 5==Just 3)
  check "negative phase" (localCycle descriptor loop (-1)==Just 7)
  check "preserve transport phrase" (seekCycle descriptor loop 23 5==Just 22)
  check "seek past loop" (seekCycle descriptor loop 23 8==Nothing)
  check "startup seek" (seekCycle descriptor loop (-1) 4==Just 1)
  check "invalid loop" (seekCycle descriptor (Just (13,1)) 0 13==Nothing)
  check "whole repeat" (seekCycle descriptor Nothing 40 0==Just 39)
  let finite = Descriptor "Finite" 13 False ["Low","High"] ["X","Y"]
  check "finite endpoint" (seekCycle finite Nothing 0 13==Just 13)
  check "finite loop rejected" (seekCycle finite loop 0 4==Nothing)
  oldHome <- getEnv "HOME"
  tmp <- D.getTemporaryDirectory >>= D.canonicalizePath
  bracket (mkdtemp (tmp </> "groove-publisher-XXXXXX")) D.removeDirectoryRecursive $ \home ->
    bracket (setEnv "HOME" home) (const (setEnv "HOME" oldHome)) $ \_ -> do
      stream <- startStream defaultConfig{cCtrlListen=False,cEnableLink=False,cVerbose=False} []
      other <- startStream defaultConfig{cCtrlListen=False,cEnableLink=False,cVerbose=False} []
      initial <- P.identityG stream
      installed <- P.newInstalledG
      gate <- newIORef Nothing
      let install = P.rewriteTrackedG stream installed 2 (initial,()) (const P.StartG) (const [silence,silence]) (const (return ())) Right (const (return ()))
          sample _ now _ _ _ = gateFrame gate now $ Frame [45,90] False [Row i [(0,3,"Opening"),(3,8,"Middle"),(8,13,"End")] [] [] (0,0,False) "score" | i <- [1,2]]
            [("Anchor",0,0)] (replicate 2 [(0,3,0),(3,8,0),(8,13,0)]) descriptor loop
      calls <- newIORef ([] :: [[Int]])
      publisher <- newPublisher
      let start handle expected actual = startPublisher handle expected actual (withPublicationG installed sample (const (descriptor,loop)) (\_ values -> modifyIORef' calls (++[values])))
      mismatch <- try (start publisher stream other) :: IO (Either IOException ())
      check "mismatched stream rejected" (either (const True) (const False) mismatch)
      baseline <- listThreads
      let extraWorkers = do
            extra <- filter (`notElem` baseline) <$> listThreads
            active <- filterM (\t -> do status <- threadStatus t; return (status/=ThreadFinished && status/=ThreadDied)) extra
            return (length active)
      start publisher stream stream
      waitFor "one boot listener" ((==1) <$> extraWorkers)
      pid <- show <$> getProcessID
      flip finally (stopPublisher publisher) $ do
        duplicate <- newPublisher
        rejected <- try (start duplicate stream stream) :: IO (Either IOException ())
        check "duplicate PID registration rejected" (either (const True) (const False) rejected)
        let entry = home </> ".pulsar-tidal-groove" </> pid
        report <- words <$> readFile (entry </> "boot")
        let root = entry </> head report
            claim = root </> "claim"
            selection = root </> "selection"
            framePath = root </> "arrangement.json"
            slot = root </> "arrangement-command"
            challenge = replicate 32 'a'
            heart = root </> ("heartbeat-" ++ challenge)
            writePrivate file raw = mask_ $ do
              let tmpFile = file ++ ".tmp"
                  clean = do exists <- D.doesFileExist tmpFile; when exists (D.removeFile tmpFile)
              (do B.writeFile tmpFile (B.pack raw)
                  setFileMode tmpFile 0o600
                  D.renameFile tmpFile file) `onException` clean
            readBytes file = B.unpack <$> B.readFile file
            readFrame = do
              exists <- D.doesFileExist framePath
              if exists then readBytes framePath else return ""
            gen raw = case filter (\x -> ':' `elem` x && all (\c -> c==':' || c>='0' && c<='9') x) (wordsByQuote raw) of
              [g] -> g
              _ -> ""
        check "loaded package report" (drop 1 report `elem` [["tdl-1.10.1-77a62669","tdl-cr-1.10.1-51f917de","link-v1"],["tdl-1.10.3-8cd927fe","tdl-cr-1.10.2-ae81ecd8","link-v1"]])
        writePrivate heart "0"
        writePrivate claim challenge
        waitFor "grant" (D.doesFileExist selection)
        waitFor "one listener and one sampler" ((==2) <$> extraWorkers)
        grant <- words <$> readBytes selection
        let token = grant !! 2
            send g values = writePrivate slot (show (token,g,values :: [Int]))
        check "challenge echo" (grant !! 1 == challenge)
        check "initial live capability" (drop 4 grant==["controls","0"])
        install
        beat <- CC.forkIO $ forM_ [1..1000 :: Int] $ \n -> do
          writePrivate heart (show n)
          CC.threadDelay 200000
        flip finally (CC.killThread beat) $ do
          waitFor "publish" (not . null . gen <$> readFrame)
          before <- gen <$> readFrame
          let inFlight = root </> "synthetic-command.tmp"
          writePrivate inFlight (show (token,before,[45,90] :: [Int]))
          createLink inFlight slot
          CC.threadDelay 300000
          check "two-link publication was not consumed" =<< D.doesFileExist slot
          check "two-link publication produced no effect" . null =<< readIORef calls
          D.removeFile inFlight
          waitFor "command accepted" ((==[[45,90]]) <$> readIORef calls)
          writePrivate inFlight (show (token,before,[10,11] :: [Int]))
          createLink inFlight slot
          CC.threadDelay 1400000
          check "expired two-link command still unpublished" =<< D.doesFileExist slot
          D.removeFile inFlight
          waitFor "expired publication consumed" (not <$> D.doesFileExist slot)
          waitFor "expired publication rejected" ((== "rejected") . last . words <$> readBytes (root </> "command-result"))
          check "new frame did not revive expired linked command" . (==[[45,90]]) =<< readIORef calls
          streamReplace stream "1" (s "native")
          waitFor "native takeover advances generation" ((\g -> not (null g) && g/=before) . gen <$> readFrame)
          send before [0,0]
          waitFor "stale after native takeover consumed" (not <$> D.doesFileExist slot)
          check "stale native command had no effect" . (==[[45,90]]) =<< readIORef calls
          nativeGeneration <- gen <$> readFrame
          install
          waitFor "generation change" ((\g -> not (null g) && g/=nativeGeneration) . gen <$> readFrame)
          after <- gen <$> readFrame
          send before [0,0]
          waitFor "stale consumed" (not <$> D.doesFileExist slot)
          send after []
          waitFor "current reset" ((==[[45,90],[]]) <$> readIORef calls)
          paused <- CC.withMVar installed $ \_ -> do
            raw <- readFrame
            send (gen raw) [10,11]
            CC.threadDelay 1200000
            return raw
          waitFor "expired command consumed" (not <$> D.doesFileExist slot)
          waitFor "fresh frame" ((\v -> not (null (gen v)) && v/=paused) <$> readFrame)
          check "expired command rejected" . (==[[45,90],[]]) =<< readIORef calls
          -- Hold each scheduler lock past publication TTL. The queued command
          -- can be consumed only once and must never mutate controls later.
          let heldLock cell = do
                raw <- readFrame
                CC.withMVar cell $ \_ -> do
                  send (gen raw) [10,11]
                  CC.threadDelay 1200000
                waitFor "lock contention consumed" (not <$> D.doesFileExist slot)
                waitFor "frame resumes" ((\v -> not (null (gen v)) && v/=raw) <$> readFrame)
                check "lock-expired edit rejected" . (==[[45,90],[]]) =<< readIORef calls
          heldLock (sStateMV stream)
          heldLock (sPMapMV stream)
          heldLock (sGlobalFMV stream)
          -- A still-current command after lock expiry must succeed.
          fresh <- gen <$> readFrame
          send fresh [40,50]
          waitFor "fresh command after contention" ((==[[45,90],[],[40,50]]) <$> readIORef calls)
          -- Simulate renderer loss while a seek waits for its tracker lock.
          CC.withMVar installed $ \_ -> do
            raw <- readFrame
            let strandedCommand=root </> ("arrangement-command-"++token++"-aaaaaaaa-bbbb-4ccc-8ddd-eeeeeeeeeeee")
            writePrivate strandedCommand (show (token,gen raw,[5] :: [Int]))
            createLink strandedCommand slot
            CC.killThread beat
            start <- getMonotonicTimeNSec
            waitFor "expired lease purged pending command" (not <$> D.doesFileExist slot)
            waitFor "expired lease purged its stranded command temporary" (not <$> D.doesFileExist strandedCommand)
            waitFor "expired lease removed selection" (not <$> D.doesFileExist selection)
            end <- getMonotonicTimeNSec
            putStrLn ("PASS expiry purged while tracker held in " ++ show ((end-start) `div` 1000000) ++ " ms")
          check "expired lease produced no callback" . (==[[45,90],[],[40,50]]) =<< readIORef calls
        waitFor "expiry clears sampler frame" (not <$> D.doesFileExist framePath)
        waitFor "expiry clears selection" (not <$> D.doesFileExist selection)
        waitFor "expired sampler joined" ((==1) <$> extraWorkers)
        -- A replayed challenge cannot receive a grant.
        writePrivate heart "0"
        writePrivate claim challenge
        waitFor "replay rejected" (not <$> D.doesFileExist claim)
        check "no replay grant" . not =<< D.doesFileExist selection
        waitFor "replayed heartbeat cleared" (not <$> D.doesFileExist heart)
        let second = replicate 32 'b'
        let stranded = root </> ("client-" ++ replicate 32 'd')
        writePrivate stranded second
        createLink stranded claim
        -- Simulated process loss between exclusive link and unlink.
        -- The publisher identifies the matching temporary inode without taking
        -- over a different claim.
        waitFor "interrupted claim repaired" (not <$> D.doesFileExist stranded)
        check "claim single-link" . (==1) . linkCount =<< getSymbolicLinkStatus claim
        waitFor "fresh lease" (D.doesFileExist selection)
        waitFor "reconnect has exactly one sampler" ((==2) <$> extraWorkers)
        next <- words <$> readBytes selection
        check "new lease token" (next !! 2 /= token)
        let secondHeart=root </> ("heartbeat-"++second)
        secondBeat <- CC.forkIO $ forM_ [1..1000 :: Int] $ \n -> do
          writePrivate secondHeart (show n)
          CC.threadDelay 200000
        flip finally (CC.killThread secondBeat) $ do
          waitFor "reconnect sample" (not . null . gen <$> readFrame)
          writePrivate (root </> ("release-"++challenge)) token
          CC.threadDelay 200000
          stillCurrent <- words <$> readBytes selection
          check "delayed release cannot revoke next lease" (stillCurrent !! 2 == next !! 2)
          putStrLn "PASS delayed release left the renewed lease current"
        writePrivate (root </> ("release-"++second)) (next !! 2)
        waitFor "release clears selection" (not <$> D.doesFileExist selection)
        waitFor "release clears claim" (not <$> D.doesFileExist claim)
        putStrLn "PASS reconnected lease released"
      waitFor "publisher listener joined" ((==0) <$> extraWorkers)
      putStrLn "PASS first publisher listener joined"
      check "publisher registration removed" . not =<< D.doesDirectoryExist (home </> ".pulsar-tidal-groove" </> pid)
      -- Live transitions run only via the explicitly network-denied test invocation.
      isolated <- lookupEnv "GROOVE_LINK_TEST_ISOLATED"
      when (isolated==Just "1") $ do
        streamEnableLink stream
        flip finally (streamDisableLink stream) $ do
          liveTest stream installed calls start home pid gate
      unless (isolated==Just "1") (putStrLn "SKIP live Link transitions: run with network denial and GROOVE_LINK_TEST_ISOLATED=1")
      putStrLn "PASS Groove publisher, stream proof, duplicate registration, package report, generation, expiry, replay and reconnect"

liveTest stream installed calls start home pid gate = do
      -- Start with actual Link on, although the boot configuration was off.
      muted <- newPublisher
      start muted stream stream
      flip finally (stopPublisher muted) $ do
        let entry = home </> ".pulsar-tidal-groove" </> pid
        report <- words <$> readFile (entry </> "boot")
        check "immutable protocol marker" (last report=="link-v1")
        let root = entry </> head report
            challenge = replicate 32 'c'
            private file raw = mask_ $ do
              let tmpFile = file ++ ".tmp"
                  clean = do exists <- D.doesFileExist tmpFile; when exists (D.removeFile tmpFile)
              (do B.writeFile tmpFile (B.pack raw)
                  setFileMode tmpFile 0o600
                  D.renameFile tmpFile file) `onException` clean
        private (root </> ("heartbeat-"++challenge)) "0"
        private (root </> "claim") challenge
        let observeHeart=root </> ("heartbeat-"++challenge)
        beat <- CC.forkIO $ forM_ [1..1000 :: Int] $ \n -> do
          private observeHeart (show n)
          CC.threadDelay 200000
        flip finally (CC.killThread beat) $ do
          waitFor "observe grant" (D.doesFileExist (root </> "selection"))
          grant <- words <$> readFile (root </> "selection")
          check "observe lease" (drop 4 grant==["observe","0"])
          waitFor "observe sample" (D.doesFileExist (root </> "arrangement.json"))
          raw <- B.unpack <$> B.readFile (root </> "arrangement.json")
          let generation raw = head (filter (\x -> ':' `elem` x && all (\c -> c==':' || c>='0' && c<='9') x) (wordsByQuote raw))
          let slot = root </> "arrangement-command"
              framePath = root </> "arrangement.json"
              selection = root </> "selection"
              resultPath = root </> "command-result"
              frameGen = generation . B.unpack <$> B.readFile framePath
              getGrant = words <$> readFile selection
              waitGrant epoch permission = waitFor ("grant " ++ permission ++ " " ++ show epoch) $
                ((== [permission,show epoch]) . drop 4 <$> getGrant)
              waitFrame epoch = waitFor ("frame epoch " ++ show epoch) $
                catchIOError ((==show epoch) . takeWhile (/=':') <$> frameGen) (const (return False))
              submit g values expected = do
                -- Ensure a fresh result, correlated to the submitted generation.
                exists <- D.doesFileExist resultPath
                when exists (D.removeFile resultPath)
                private slot (show (grant !! 2,g,values :: [Int]))
                waitFor "command result" (D.doesFileExist resultPath)
                result <- words <$> readFile resultPath
                check "command generation/status" (result !! 1==g && last result==expected)
              noCallbacks = check "observe/stale command no callbacks" . (==[[45,90],[],[40,50]]) =<< readIORef calls
          private slot (show (grant !! 2,generation raw,[45,90] :: [Int]))
          waitFor "observe command rejected" (D.doesFileExist (root </> "command-result"))
          result <- words <$> readFile (root </> "command-result")
          check "observe command no effect" (last result=="rejected")
          noCallbacks
          streamDisableLink stream
          waitGrant 1 "controls"
          waitFrame 1
          oldGeneration <- frameGen
          -- Hold the tracker across the entire off/on/off round trip, with
          -- a pending XY command. Listener must advance epochs independently.
          CC.withMVar installed $ \_ -> do
            private slot (show (grant !! 2,oldGeneration,[10,20] :: [Int]))
            streamEnableLink stream
            waitGrant 2 "observe"
            streamDisableLink stream
            waitGrant 3 "controls"
          waitFrame 3
          waitFor "pending command consumed" (not <$> D.doesFileExist slot)
          noCallbacks
          submit oldGeneration [] "rejected"
          submit oldGeneration [5] "rejected"
          noCallbacks
          latest <- frameGen
          -- A claimed command can wait inside guardedEditG on the state
          -- lock. Recheck capability after that wait, not merely at intake.
          CC.withMVar (sStateMV stream) $ \_ -> do
            exists <- D.doesFileExist resultPath
            when exists (D.removeFile resultPath)
            private slot (show (grant !! 2,latest,[70,80] :: [Int]))
            waitFor "pending claimed before state lock" (not <$> D.doesFileExist slot)
            streamEnableLink stream
            waitGrant 4 "observe"
          waitFor "claimed command receives result" (D.doesFileExist resultPath)
          claimed <- words <$> readFile resultPath
          check "guarded dispatch rejects changed capability" (claimed !! 1==latest && last claimed=="rejected")
          noCallbacks
          waitFrame 4
          observeGeneration <- frameGen
          check "live observed generation advanced" (latest/=observeGeneration)
          forM_ [[12,13],[],[5]] $ \values -> submit observeGeneration values "rejected"
          noCallbacks
          streamDisableLink stream
          waitGrant 5 "controls"
          waitFrame 5
          restored <- frameGen
          submit restored [30,40] "submitted"
          submit restored [] "submitted"
          submit restored [5] "submitted"
          check "restored XY and reset" . (==[[45,90],[],[40,50],[30,40],[]]) =<< readIORef calls
          -- Flip Link during a blocked frame evaluation. The old frame
          -- remains valid for observation until a matching new frame arrives;
          -- it must not be withdrawn or consume a score serial.
          entered <- CC.newEmptyMVar
          resume <- CC.newEmptyMVar
          writeIORef gate (Just (entered,resume))
          check "publisher entered gated sample" . (==Just ()) =<< timeout 4000000 (CC.takeMVar entered)
          oldFrame <- frameGen
          exists <- D.doesFileExist resultPath
          when exists (D.removeFile resultPath)
          private slot (show (grant !! 2,oldFrame,[80,90] :: [Int]))
          streamEnableLink stream
          waitGrant 6 "observe"
          CC.putMVar resume ()
          CC.withMVar installed $ \_ -> do
            check "capability change retains current unexpired frame" =<< D.doesFileExist framePath
            retained <- frameGen
            check "stale sample not published" (retained==oldFrame)
          waitFor "stale in-sample intent rejected" (D.doesFileExist resultPath)
          rejected <- words <$> readFile resultPath
          check "stale sample command result" (rejected !! 1==oldFrame && last rejected=="rejected")
          waitFrame 6
          replacement <- frameGen
          check "capability change does not replace score serial" (dropWhile (/=':') replacement==dropWhile (/=':') oldFrame)
          check "stale intent did not edit" . (==[[45,90],[],[40,50],[30,40],[]]) =<< readIORef calls
          putStrLn "PASS epoch changes during sample retain observation and score serial"
          finalGrant <- getGrant
          check "same lease after restoration" (finalGrant !! 2 == grant !! 2)
          check "boot marker unchanged" . (==report) . words =<< readFile (entry </> "boot")
          putStrLn "PASS actual Link, observed epoch changes, stale pending rejection and same-lease XY/reset/seek recovery"

wordsByQuote [] = []
wordsByQuote raw = let (x,rest) = break (=='"') raw in x:case rest of
  [] -> []
  _:xs -> wordsByQuote xs
