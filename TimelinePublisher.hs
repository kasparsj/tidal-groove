{-# LANGUAGE TemplateHaskell, ForeignFunctionInterface, ExistentialQuantification #-}
-- Transport and publication for composition-defined Groove arrangements.
module TimelinePublisher
  ( Descriptor(..), Frame(..), Row(..), Publisher
  , newPublisher, stopPublisher, startPublisher, seekCycle, localCycle, scheduleSeekIfIdle
  , Publication(..), withPublicationG, compositionFrameG, applyControlsG
  ) where

import Sound.Tidal.Context hiding (array, when, mask)
import qualified Performance as P
import Variation (VoicePolicy, xy, liveMove, resetControlsG)
import qualified Data.Map.Strict as M
import qualified Control.Concurrent as CC
import Control.DeepSeq (force)
import Control.Exception (evaluate, finally, fromException, bracketOnError, onException, try, SomeException, mask, mask_, AsyncException(ThreadKilled), SomeAsyncException, catch, throwIO)
import Control.Monad (forever, forM_, unless, when)
import qualified Control.Concurrent.STM as STM
import qualified Sound.Tidal.Clock as Clock
import Language.Haskell.TH (namePackage, stringE)
import System.Timeout (timeout)
import qualified Data.Set as Set
import qualified Data.ByteString.Char8 as B
import Data.IORef
import System.Mem.StableName (StableName, eqStableName)
import Data.Maybe (catMaybes)
import Data.Word (Word64)
import qualified Data.List as L
import Data.Time.Clock.POSIX (getPOSIXTime)
import qualified Sound.Tidal.Link as Link
import Foreign.C.Types (CBool(..))
import GHC.Clock (getMonotonicTimeNSec)
import Numeric (showHex)
import qualified System.Directory as D
import System.FilePath ((</>), takeDirectory)
import System.IO (IOMode(ReadMode), withBinaryFile, openTempFile, hClose, hPutStr)
import System.IO.Error (catchIOError, isDoesNotExistError, isAlreadyExistsError)
import System.Posix.Files
import qualified System.Posix.IO as IO
import System.Posix.Process (getProcessID)
import System.Posix.Directory (createDirectory)
import System.Posix.User (getEffectiveUserID)
import Text.Read (readMaybe)

data Descriptor = Descriptor String Int Bool [String] [String]
  deriving (Eq, Show)
data Row = Row Int [(Int,Int,String)] [Double] [Double] (Int,Int,Bool) String
data Frame = Frame [Int] Bool [Row] [(String,Int,Int)] [[(Int,Int,Int)]] Descriptor (Maybe (Int,Int))

-- Sample shared feedback and ownership from the publisher's coherent snapshot.
-- Only the musical scheduling, windows, positions and written reference
-- patterns come from the composition.
compositionFrameG :: VoicePolicy -> (Time -> (Int,Int))
  -> (Time -> State -> Int -> (Int,Int,Bool)) -> [ControlPattern]
  -> (Int -> [(Int,Int,String)]) -> [(String,Int,Int)] -> [[(Int,Int,Int)]]
  -> (Descriptor,Maybe (Int,Int)) -> Time -> ValueMap -> PlayMap -> PlayMap -> Frame
compositionFrameG policy follow positions references windows anchors runs (descriptor,loop) now vs tracks following =
  Frame (P.feedbackG policy follow t state) (xy (liveMove state) /= Nothing)
    (map row (P.trackFramesG positions references now vs tracks)) anchors runs descriptor loop
  where
    t = sam now
    state = State (Arc t t) vs
    status i | M.member (show i) following = "score"
             | M.member (show i) tracks = "native"
             | otherwise = "off"
    row r =
      let i = P.trackNumberG r
          owner = status i
          position = if owner == "score" then P.trackPositionG r else (-1,-1,False)
      in Row i (windows i) (P.writtenStepsG r) (P.performedStepsG r) position owner

applyControlsG :: VoicePolicy -> Stream -> [Int] -> IO ()
applyControlsG policy stream values = case values of
  [x,y] -> P.padG stream (pure (fromIntegral x/127)) (pure (fromIntegral y/127))
  [] -> resetControlsG policy stream
  _ -> return ()

bounds :: Descriptor -> Maybe (Int,Int) -> Maybe (Int,Int)
bounds (Descriptor _ len repeating _ _) loop
  | len <= 0 = Nothing
  | otherwise = case loop of
      Nothing -> Just (0,len)
      Just (origin,width) | repeating && origin>=0 && width>0 && width<=len && origin<=len-width -> Just (origin,width)
      _ -> Nothing

localCycle :: Descriptor -> Maybe (Int,Int) -> Time -> Maybe Time
localCycle desc@(Descriptor _ _ repeating _ _) loop now = do
  (origin,width) <- bounds desc loop
  let w = fromIntegral width
  return $ if repeating then fromIntegral origin + now - fromInteger (floor (now/w))*w else now

seekCycle :: Descriptor -> Maybe (Int,Int) -> Time -> Int -> Maybe Time
seekCycle desc@(Descriptor _ len repeating _ _) loop now target = do
  (origin,width) <- bounds desc loop
  if repeating
    then if target>=origin && target-origin<width
      then Just (fromInteger (floor (max 0 now / fromIntegral width))*fromIntegral width + fromIntegral (target-origin))
      else Nothing
    else if target>=0 && target<=len then Just (fromIntegral target) else Nothing

type Worker = (CC.ThreadId, CC.MVar Bool)
type Publisher = CC.MVar (Maybe Worker)

newPublisher :: IO Publisher
newPublisher = CC.newMVar Nothing

stopWorker :: Maybe Worker -> IO ()
stopWorker previous = forM_ previous $ \(thread,done) -> do
  joined <- timeout 2000000 $ do
    finished <- CC.tryReadMVar done
    case finished of
      Just ok -> return ok
      Nothing -> CC.killThread thread >> CC.readMVar done
  unless (joined==Just True) (fail "Groove worker did not join cleanly")

stopPublisher :: Publisher -> IO ()
stopPublisher publisher = CC.modifyMVar_ publisher $ \previous -> stopWorker previous >> return Nothing

jsonText :: String -> String
jsonText str = "\"" ++ concatMap escape str ++ "\""
  where
    escape '"' = "\\\""
    escape '\\' = "\\\\"
    escape c | c < ' ' = let h = showHex (fromEnum c) "" in "\\u" ++ replicate (4-length h) '0' ++ h
             | otherwise = [c]

array :: [String] -> String
array values = "[" ++ L.intercalate "," values ++ "]"

boolean :: Bool -> String
boolean yes = if yes then "true" else "false"

encode :: String -> Integer -> Time -> String -> Frame -> String
encode token stamp now generation (Frame controls xy rows anchors runs (Descriptor title len repeating lanes labels) loop) =
  array [jsonText token,show stamp,show (fromRational now :: Double),show controls,boolean xy,
    array (map row rows),array (map anchor anchors),jsonText generation,
    show (map (map (\(a,b,k) -> [a,b,k])) runs),
    array [jsonText title,show len,boolean repeating,array (map jsonText lanes),array (map jsonText labels)],
    "1",maybe "null" (\(a,b) -> show [a,b]) loop]
  where
    anchor (name,x,y) = array [jsonText name,show x,show y]
    row (Row i windows written performed (scheduled,effective,held) status) =
      array [show i,array (map (\(a,b,name) -> array [show a,show b,jsonText name]) windows),
        show written,show performed,array [show scheduled,show effective,boolean held],jsonText status]

missing :: IO a -> a -> IO a
missing action fallback = catchIOError action $ \e -> if isDoesNotExistError e then return fallback else ioError e

remove :: FilePath -> IO ()
remove file = missing (D.removeFile file) ()

-- Exact compile-time identities of the definitions used by this loaded module.
loadedUnits :: (String,String)
loadedUnits = ($(stringE (maybe "" id (namePackage 'streamGetNow))),
               $(stringE (maybe "" id (namePackage ''Pattern))))

supported :: Bool
supported = loadedUnits `elem`
  [("tdl-1.10.1-77a62669","tdl-cr-1.10.1-51f917de"),
   ("tdl-1.10.3-8cd927fe","tdl-cr-1.10.2-ae81ecd8")]

sameFile :: FileStatus -> FileStatus -> Bool
sameFile a b = deviceID a==deviceID b && fileID a==fileID b

privateDir :: FilePath -> IO FileStatus
privateDir dir = do
  stat <- getSymbolicLinkStatus dir
  uid <- getEffectiveUserID
  root <- D.canonicalizePath dir
  unless (root==dir && isDirectory stat && fileOwner stat==uid && fileMode stat `intersectFileModes` accessModes==ownerModes)
    (fail "Unsafe Groove directory")
  return stat

readSlot :: FilePath -> Int -> IO (Maybe (String,FileStatus))
readSlot file limit = catchIOError (mask $ \restore -> do
  fd <- IO.openFd file IO.ReadOnly IO.defaultFileFlags{IO.nonBlock=True,IO.nofollow=True}
  (stat,uid) <- ((,) <$> getFdStatus fd <*> getEffectiveUserID) `onException` IO.closeFd fd
  if not (isRegularFile stat && linkCount stat==1 && fileOwner stat==uid &&
    fileMode stat `intersectFileModes` accessModes==ownerReadMode `unionFileModes` ownerWriteMode &&
    fileSize stat<=fromIntegral limit) then IO.closeFd fd >> return Nothing else do
    -- Transfer descriptor ownership to the handle under mask. The raw fd is
    -- never closed again after a successful transfer, even on cancellation.
    h <- IO.fdToHandle fd `onException` IO.closeFd fd
    (bytes,after) <- restore ((,) <$> B.hGet h (limit+1) <*> getFdStatus fd) `finally` hClose h
    return $ if linkCount after==1 && sameFile stat after &&
      B.length bytes<=limit && fromIntegral (B.length bytes)==fileSize stat
      then Just (B.unpack bytes,stat) else Nothing) (const (return Nothing))

atomicWrite :: IO Bool -> FilePath -> String -> IO ()
atomicWrite stillOwned file value = do
  ok <- stillOwned
  unless ok (fail "Groove root replaced")
  bracketOnError (openTempFile (takeDirectory file) "groove.tmp")
    (\(tmp,h) -> (catchIOError (hClose h) (const (return ()))) `finally`
      (stillOwned >>= \owned -> when owned (remove tmp))) $ \(tmp,h) -> do
      hPutStr h value
      hClose h
      current <- stillOwned
      unless current (fail "Groove publication directory replaced")
      D.renameFile tmp file

nonce :: IO String
nonce = withBinaryFile "/dev/urandom" ReadMode $ \h -> do
  bytes <- B.hGet h 16
  unless (B.length bytes==16) (fail "Missing boot entropy")
  return (concatMap (\c -> let h' = showHex (fromEnum c) "" in replicate (2-length h') '0' ++ h') (B.unpack bytes))

validNonce :: String -> Bool
validNonce n = length n==32 && all (`elem` ("0123456789abcdef" :: String)) n

-- Used only after the installed score, lease and deadline have been checked.
-- There is no waiting for an occupied scheduler slot and no automatic retry.
scheduleSeekIfIdle :: Stream -> Time -> IO Bool
scheduleSeekIfIdle stream cycle = STM.atomically $ do
  let slot = Clock.rAction (sClockRef stream)
  current <- STM.readTVar slot
  case current of
    Clock.NoAction -> STM.writeTVar slot (Clock.SetCycle cycle) >> return True
    _ -> return False

foreign import ccall unsafe "abl_link_is_enabled" linkEnabled :: Link.AbletonLink -> IO CBool

-- A failed/indeterminate native read is not permission. Preserve cancellation.
readLink :: Stream -> IO (Maybe Bool)
readLink stream = catch (do
  enabled <- linkEnabled (Clock.rAbletonLink (sClockRef stream))
  return $ case enabled of
    0 -> Just False
    1 -> Just True
    _ -> Nothing) $ \err ->
      case fromException err :: Maybe SomeAsyncException of
        Just _ -> throwIO err
        Nothing -> return Nothing

sameLink :: Stream -> Stream -> Bool
sameLink a b = case (Clock.rAbletonLink (sClockRef a),Clock.rAbletonLink (sClockRef b)) of
  (Link.AbletonLink x,Link.AbletonLink y) -> x==y

type Capability = CC.MVar (Maybe Bool,Integer)

refreshCapability :: Stream -> Capability -> IO (Maybe Bool,Integer)
refreshCapability stream cell = CC.modifyMVar cell $ \(before,epoch) -> do
  now <- readLink stream
  let next = (now,if now==before then epoch else epoch+1)
  return (next,next)

data Lease = Lease String String Integer Word64 FileStatus Worker Capability

-- Sample and consume the current composition while its edit lock is held.
data Publication = forall a. Publication
  (P.InstalledScore a)
  (a -> Time -> ValueMap -> PlayMap -> PlayMap -> Frame)
  (a -> (Descriptor,Maybe (Int,Int)))
  (Stream -> [Int] -> IO ())

data ScoreName = forall a. ScoreName (StableName a)
instance Eq ScoreName where
  ScoreName a == ScoreName b = eqStableName a b

withPublicationG :: CC.MVar (Maybe (P.InstalledScore a))
  -> (a -> Time -> ValueMap -> PlayMap -> PlayMap -> Frame)
  -> (a -> (Descriptor,Maybe (Int,Int)))
  -> (Stream -> [Int] -> IO ()) -> (Maybe Publication -> IO ()) -> IO Bool
withPublicationG installed sampleFrame transport apply use = mask $ \restore -> do
  active <- CC.tryTakeMVar installed
  case active of
    Nothing -> return False
    Just value -> do
      restore (use (fmap (\score -> Publication score sampleFrame transport apply) value))
        `finally` CC.putMVar installed value
      return True

startPublisher :: Publisher -> Stream -> Stream
  -> ((Maybe Publication -> IO ()) -> IO Bool) -> IO ()
startPublisher publisher expected attached acquire =
  CC.modifyMVar_ publisher $ \previous -> do
    unless (P.sameStreamG expected attached &&
            Clock.rAction (sClockRef expected)==Clock.rAction (sClockRef attached) &&
            sameLink expected attached) (fail "Groove stream mismatch")
    unless supported (fail "Unsupported loaded Groove units")
    unless (maybe True (const False) previous) (fail "Groove publisher already registered")
    home <- D.getHomeDirectory >>= D.canonicalizePath
    let parent = home </> ".pulsar-tidal-groove"
    catchIOError (createDirectory parent ownerModes) $ \e ->
      if isAlreadyExistsError e then return () else ioError e
    parentStat <- privateDir parent
    pid <- show <$> getProcessID
    let entry = parent </> pid
    createDirectory entry ownerModes
    entryStat <- privateDir entry
    boot <- nonce
    let root = entry </> boot
    createDirectory root ownerModes
    rootStat <- privateDir root
    let bootFile = entry </> "boot"
        bootReport = unwords [boot,fst loadedUnits,snd loadedUnits,"link-v1"]
    let directoriesOwned = catchIOError (and <$> sequence
                  [sameFile parentStat <$> privateDir parent,
                   sameFile entryStat <$> privateDir entry,
                   sameFile rootStat <$> privateDir root]) (const (return False))
    atomicWrite directoriesOwned bootFile bootReport
    marker <- getSymbolicLinkStatus bootFile
    let owned = do
          dirs <- directoriesOwned
          if not dirs then return False else
            maybe False (\(raw,stat) -> raw==bootReport && sameFile stat marker) <$> readSlot bootFile 256
        cleanup files = owned >>= \ok -> when ok (mapM_ (remove . (root </>)) files)
        claim = root </> "claim"
        selection = root </> "selection"
        framePath = root </> "arrangement.json"
        command = root </> "arrangement-command"
        claimed = command ++ ".read"
        leaseTime = 1000000000
        note challenge session counter capability = do
          (link,epoch) <- refreshCapability expected capability
          let grant = unwords [boot,challenge,session,show counter,if link==Just False then "controls" else "observe",show epoch]
          previous <- readSlot selection 256
          unless (fmap fst previous==Just grant) (atomicWrite owned selection grant)
        heartbeat challenge = do
          slot <- readSlot (root </> ("heartbeat-" ++ challenge)) 64
          return (slot >>= readMaybe . fst :: Maybe Integer)
        -- If a client dies in the link/unlink window, its claim has two
        -- links. Remove only the matching protocol temporary inode before
        -- reading the now-single-link claim. A live client tolerates ENOENT.
        repairClaim = do
          stat <- missing (Just <$> getSymbolicLinkStatus claim) Nothing
          uid <- getEffectiveUserID
          forM_ stat $ \st -> when (isRegularFile st && linkCount st==2 && fileOwner st==uid &&
            fileMode st `intersectFileModes` accessModes==ownerReadMode `unionFileModes` ownerWriteMode && fileSize st<=64) $ do
              names <- D.listDirectory root
              unless (length names<=512) (fail "Too many Groove rendezvous entries")
              let temporary name = "client-" `L.isPrefixOf` name && validNonce (drop 7 name)
              matches <- catMaybes <$> mapM (\name -> do
                current <- missing (Just <$> getSymbolicLinkStatus (root </> name)) Nothing
                return $ if maybe False (sameFile st) current then Just name else Nothing) (filter temporary names)
              case matches of
                [name] -> cleanup [name]
                _ -> return ()
        claimOwned challenge stat = do
          observed <- readSlot claim 64
          return (maybe False (\(raw,current) -> raw==challenge && sameFile stat current) observed)
        release challenge session = do
          slot <- readSlot (root </> ("release-" ++ challenge)) 128
          return (fmap fst slot==Just session)
    lease <- CC.newMVar Nothing
    replayed <- newIORef Set.empty
    let clear (Lease challenge session _ _ stat worker _) = do
          stopWorker (Just worker)
          cleanup ["selection","arrangement.json","arrangement-command","arrangement-command.read","command-result",
                   "heartbeat-"++challenge,"release-"++challenge]
          ok <- owned
          when ok $ do
            names <- D.listDirectory root
            uid <- getEffectiveUserID
            let prefix = "arrangement-command-" ++ session ++ "-"
                validUUID value = length value==36 && map (value !!) [8,13,18,23]=="----" &&
                  validNonce (filter (/='-') value)
            forM_ (filter (\name -> prefix `L.isPrefixOf` name && validUUID (drop (length prefix) name)) names) $ \name -> do
              temp <- missing (Just <$> getSymbolicLinkStatus (root </> name)) Nothing
              forM_ temp $ \st -> when (isRegularFile st && fileOwner st==uid && linkCount st==1 &&
                fileMode st `intersectFileModes` accessModes==ownerReadMode `unionFileModes` ownerWriteMode)
                (cleanup [name])
          ours <- claimOwned challenge stat
          when ours (cleanup ["claim"])
        authorized session = do
          ok <- owned
          now <- getMonotonicTimeNSec
          current <- CC.readMVar lease
          case current of
            Just (Lease challenge active _ stamp stat _ _) | ok && active==session && now-stamp<leaseTime -> do
              ours <- claimOwned challenge stat
              released <- release challenge session
              return (ours && not released)
            _ -> return False
        result session generation stat status =
          atomicWrite owned (root </> "command-result")
            (unwords [session,generation,show (deviceID stat),show (fileID stat),status])
        sample session capability = do
          prev <- newIORef (Nothing,0 :: Integer)
          lastPublished <- newIORef Nothing
          pendingSince <- newIORef Nothing
          let serialFor score current = do
                name <- ScoreName <$> P.stableG score
                (previousName,serial) <- readIORef prev
                if previousName==Just (name,current) then return serial else do
                  writeIORef prev (Just (name,current),serial+1)
                  return (serial+1)
              generation epoch serial = show (epoch :: Integer) ++ ":" ++ show serial
              withdraw = do
                modifyIORef' prev (\(_,serial) -> (Nothing,serial))
                writeIORef lastPublished Nothing
                cleanup ["arrangement.json"]
              takeCommand = do
                pending <- missing (Just <$> getSymbolicLinkStatus command) Nothing
                -- The writer publishes via link then unlink. Do not claim a
                -- file during that window, as it is not yet a single-link slot.
                case pending of
                  Nothing -> writeIORef pendingSince Nothing >> return Nothing
                  Just stat -> do
                    now <- getMonotonicTimeNSec
                    previous <- readIORef pendingSince
                    let observed = case previous of
                          Just (seen,t) | sameFile seen stat -> t
                          _ -> now
                    writeIORef pendingSince (Just (stat,observed))
                    if linkCount stat/=1 then return Nothing else do
                      hasCommand <- missing (D.renameFile command claimed >> return True) False
                      if not hasCommand then return Nothing else do
                        input <- readSlot claimed 1024 `finally` remove claimed
                        writeIORef pendingSince Nothing
                        return ((\(raw,actual) -> (raw,actual,observed)) <$> input)
              rejectPending = do
                input <- takeCommand
                forM_ input $ \(raw,stat,_) -> case readMaybe raw :: Maybe (String,String,[Integer]) of
                  Just (token,gen,_) | token==session -> result session gen stat "rejected"
                  _ -> return ()
              consume apply transport epoch serial ident set = do
                input <- takeCommand
                forM_ input $ \(raw,stat,observed) -> case readMaybe raw :: Maybe (String,String,[Integer]) of
                  Just (token,gen,values) | token==session && gen==generation epoch serial -> do
                    frame <- readIORef lastPublished
                    now <- getMonotonicTimeNSec
                    let deadline = case frame of
                          Just (publishedGeneration,t) | publishedGeneration==gen -> min (t+leaseTime) (observed+leaseTime)
                          _ -> 0
                        allowed = do
                          live <- authorized session
                          current <- refreshCapability expected capability
                          t <- getMonotonicTimeNSec
                          return (live && current==(Just False,epoch) && t<deadline)
                    if now>=deadline then result session gen stat "rejected" else do
                      outcome <- newIORef "rejected"
                      dispatch <- timeout (fromIntegral ((deadline-now) `div` 1000)) $
                        P.guardedEditG expected ident $ \stream -> do
                          ok <- allowed
                          when ok $ case values of
                            [x,y] | all (\v -> v>=0 && v<=127) [x,y] -> apply stream (map fromInteger values) >> writeIORef outcome "submitted"
                            [] -> apply stream [] >> writeIORef outcome "submitted"
                            [target] | target>=0 && target<=toInteger (maxBound :: Int) -> do
                              nowCycle <- streamGetNow stream
                              let (descriptor,loop) = transport set
                              forM_ (seekCycle descriptor loop nowCycle (fromInteger target)) $ \cycle -> do
                                still <- allowed
                                when still $ do
                                  accepted <- scheduleSeekIfIdle stream cycle
                                  writeIORef outcome (if accepted then "submitted" else "busy")
                            _ -> return ()
                      status <- maybe (return "uncertain") (const (readIORef outcome)) dispatch
                      result session gen stat status
                  Just (token,gen,_) | token==session -> result session gen stat "rejected"
                  _ -> return ()
              expireFrame = do
                frame <- readIORef lastPublished
                now <- getMonotonicTimeNSec
                when (maybe True (\(_,t) -> now-t>=leaseTime) frame) (cleanup ["arrangement.json"])
              publish active = do
                allowed <- authorized session
                identityResult <- timeout 250000 (P.scoreSnapshotG expected)
                case (identityResult,active) of
                  (Just (current,tracks),Just (Publication score@(P.InstalledScore installedIdent claimedTracks set) sampleFrame transport apply)) | allowed && snd current == snd installedIdent -> do
                    following <- P.followingTracksG claimedTracks tracks
                    serial <- serialFor score current
                    -- The dispatch owns its own deadline. Never interrupt it
                    -- using the sampling timeout after claiming a command.
                    (_,epoch) <- refreshCapability expected capability
                    consume apply transport epoch serial current set
                    (_,sampleEpoch) <- refreshCapability expected capability
                    let gen = generation sampleEpoch serial
                    sampled <- getMonotonicTimeNSec
                    snapshot <- timeout 250000 $ do
                      now <- streamGetNow expected
                      vs <- P.readGState expected
                      stamp <- floor . (*1000) <$> getPOSIXTime
                      raw <- evaluate (force (encode session stamp now gen (sampleFrame set now vs tracks following)))
                      identity <- P.identityG expected
                      return (raw,identity)
                    stillAllowed <- authorized session
                    (_,liveEpoch) <- refreshCapability expected capability
                    case snapshot of
                      Just (raw,identity) | identity==current && stillAllowed ->
                        if liveEpoch==sampleEpoch then do
                          atomicWrite owned framePath raw
                          writeIORef lastPublished (Just (gen,sampled))
                        else do
                          -- Capability changed during encoding; the candidate
                          -- is stale, but the installed score is still valid.
                          rejectPending
                          expireFrame
                      Nothing -> expireFrame
                      _ -> rejectPending >> withdraw
                  (Nothing,_) -> expireFrame
                  _ -> rejectPending >> withdraw
          forever $ do
            -- Acquire the tracker without waiting. Release it even when the
            -- listener cancels this sampler. Identity and snapshot reads have
            -- their own bounds so no timeout can erase an already claimed result.
            acquired <- acquire publish
            unless acquired expireFrame
            CC.threadDelay 125000
        start challenge counter stamp stat = mask_ $ do
          sessionNonce <- nonce
          let session = "p-" ++ pid ++ "-" ++ sessionNonce
          capability <- readLink expected >>= \link -> CC.newMVar (link,0)
          done <- CC.newEmptyMVar
          thread <- CC.forkIOWithUnmask $ \unmask -> unmask (sample session capability) `finally` CC.putMVar done True
          let worker = (thread,done)
          CC.modifyMVar_ lease (const (return (Just (Lease challenge session counter stamp stat worker capability))))
          note challenge session counter capability
        listener = do
          ok <- owned
          unless ok (fail "Groove root replaced")
          now <- getMonotonicTimeNSec
          active <- CC.readMVar lease
          case active of
            Just current@(Lease challenge session lastCounter stamp stat worker capability) -> do
              counter <- heartbeat challenge
              released <- release challenge session
              workerEnded <- not <$> CC.isEmptyMVar (snd worker)
              ours <- claimOwned challenge stat
              if released || workerEnded || not ours || now-stamp>=leaseTime then do
                clear current
                CC.modifyMVar_ lease (const (return Nothing))
              else do
                let n = maybe lastCounter (max lastCounter) counter
                when (n>lastCounter) $
                  CC.modifyMVar_ lease (const (return (Just (Lease challenge session n now stat worker capability))))
                -- Refresh independently of the sampler, even while the score
                -- tracker or scheduler locks are held. No lease change needed.
                note challenge session n capability
            Nothing -> do
              repairClaim
              proposed <- readSlot claim 64
              forM_ proposed $ \(challenge,stat) -> do
                used <- readIORef replayed
                if not (validNonce challenge) || Set.member challenge used then do
                  ours <- claimOwned challenge stat
                  when ours (cleanup (["claim"] ++ (if validNonce challenge then ["heartbeat-"++challenge,"release-"++challenge] else [])))
                else do
                  ours <- claimOwned challenge stat
                  when ours $ do
                    modifyIORef' replayed (Set.insert challenge)
                    start challenge 0 now stat
          CC.threadDelay 50000
        finish = do
          active <- CC.swapMVar lease Nothing
          forM_ active clear
          ok <- owned
          when ok $ do
            cleanup ["claim","selection","arrangement.json","arrangement-command","arrangement-command.read","command-result"]
            -- A release/heartbeat may arrive late after its lease was cleared.
            -- It carries an old challenge and can never authorize a new lease.
            -- Remove only files associated with this boot's recorded challenges.
            previous <- readIORef replayed
            forM_ previous $ \challenge -> cleanup ["heartbeat-"++challenge,"release-"++challenge]
            names <- D.listDirectory root
            uid <- getEffectiveUserID
            let clientTemp name = "client-" `L.isPrefixOf` name && validNonce (drop 7 name)
            forM_ (filter clientTemp names) $ \name -> do
              stat <- getSymbolicLinkStatus (root </> name)
              when (isRegularFile stat && fileOwner stat==uid && linkCount stat==1 &&
                fileMode stat `intersectFileModes` accessModes==ownerReadMode `unionFileModes` ownerWriteMode)
                (cleanup [name])
            D.removeDirectory root
            remove (entry </> "boot")
            D.removeDirectory entry
    done <- CC.newEmptyMVar
    thread <- CC.forkFinally (forever listener) $ \res -> do
      cleaned <- try finish :: IO (Either SomeException ())
      case cleaned of
        Right () -> do
          CC.putMVar done True
          case res of
            Left err | fromException err/=Just ThreadKilled -> putStrLn ("Groove publisher stopped: " ++ show err)
            _ -> return ()
        Left _ -> do
          -- Leave the exclusive registration in place when cleanup could
          -- not join an owned worker. A future hook must not take it over.
          CC.putMVar done False
          putStrLn "Groove publisher cleanup failed; restart the interpreter before registering again"
    return (Just (thread,done))
