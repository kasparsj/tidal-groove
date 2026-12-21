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
import System.Environment (setEnv, getEnv)
import System.Posix.Temp (mkdtemp)

check label ok = unless ok (fail label)

descriptor = Descriptor "Synthetic" 13 True ["Low","High"] ["X","Y"]

waitFor label predicate = go (80 :: Int)
  where go 0 = fail label
        go n = do
          ok <- predicate
          unless ok (CC.threadDelay 50000 >> go (n-1))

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
      let install = P.installTrackedG stream initial installed () (P.installG stream [silence,silence])
          sample _ _ _ _ = Frame [45,90] False [Row i [(0,3,"Opening"),(3,8,"Middle"),(8,13,"End")] [] [] (0,0,False) "score" | i <- [1,2]]
            [("Anchor",0,0)] (replicate 2 [(0,3,0),(3,8,0),(8,13,0)]) descriptor loop
      calls <- newIORef ([] :: [[Int]])
      publisher <- newPublisher
      let start handle expected actual = startPublisher handle expected actual installed 2 sample (const (descriptor,loop)) (\_ values -> modifyIORef' calls (++[values]))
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
        check "loaded package report" (drop 1 report `elem` [["tdl-1.10.1-77a62669","tdl-cr-1.10.1-51f917de","controls"],["tdl-1.10.3-8cd927fe","tdl-cr-1.10.2-ae81ecd8","controls"]])
        writePrivate heart "0"
        writePrivate claim challenge
        waitFor "grant" (D.doesFileExist selection)
        waitFor "one listener and one sampler" ((==2) <$> extraWorkers)
        grant <- words <$> readBytes selection
        let token = grant !! 2
            send g values = writePrivate slot (show (token,g,values :: [Int]))
        check "challenge echo" (grant !! 1 == challenge)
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
          install
          waitFor "generation change" ((\g -> not (null g) && g/=before) . gen <$> readFrame)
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
      -- Metadata-only simulation, never start Link. Mutate the stream record's
      -- configuration while keeping the existing no-target scheduler.
      let observe = stream {sConfig=(sConfig stream){cEnableLink=True}}
      muted <- newPublisher
      start muted observe observe
      flip finally (stopPublisher muted) $ do
        let entry = home </> ".pulsar-tidal-groove" </> pid
        report <- words <$> readFile (entry </> "boot")
        check "Link-disabled controls reported conservatively" (last report=="observe")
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
          check "observe lease" (last grant=="observe")
          waitFor "observe sample" (D.doesFileExist (root </> "arrangement.json"))
          raw <- B.unpack <$> B.readFile (root </> "arrangement.json")
          let gen = head (filter (\x -> ':' `elem` x && all (\c -> c==':' || c>='0' && c<='9') x) (wordsByQuote raw))
          private (root </> "arrangement-command") (show (grant !! 2,gen,[45,90] :: [Int]))
          waitFor "observe command rejected" (D.doesFileExist (root </> "command-result"))
          result <- words <$> readFile (root </> "command-result")
          check "observe command no effect" (last result=="rejected")
          check "observe no new callbacks" . (==[[45,90],[],[40,50]]) =<< readIORef calls
      putStrLn "PASS Groove publisher, stream proof, duplicate registration, package report, generation, expiry, replay and reconnect"

wordsByQuote [] = []
wordsByQuote raw = let (x,rest) = break (=='"') raw in x:case rest of
  [] -> []
  _:xs -> wordsByQuote xs
