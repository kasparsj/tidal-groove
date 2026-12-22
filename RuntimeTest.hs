{-# LANGUAGE OverloadedStrings, NoMonomorphismRestriction #-}
import qualified Runtime as R
import qualified Performance as P
import qualified Variation as V
import Groove (Phrase(..),lane)
import Sound.Tidal.Context
import Control.Concurrent (readMVar, forkFinally, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (try,SomeException,bracket)
import Control.Monad (unless,void)
import qualified Data.Map.Strict as M
import qualified System.Directory as D
import System.Environment (getEnv,setEnv)
import System.FilePath ((</>))
import System.Posix.Temp (mkdtemp)

type Row = (String,Pattern String)
row :: String -> [Pattern String] -> Either String Row
row name [sound] = Right (name,sound)
row _ _ = Left "Expected one sound"

movement :: String -> Int -> Pattern String -> P.Movement Row (Pattern String)
movement name y sound = P.Movement name y (P.ScoreSpec fst row (pure . s . snd)) (Phrase 4 [("A",sound)]) [s . flip lane snd]

check :: String -> Bool -> IO ()
check msg ok = unless ok (error msg)
reject :: IO a -> IO ()
reject action = do
  result <- try (void action) :: IO (Either SomeException ())
  check "expected rejection" (either (const True) (const False) result)

main :: IO ()
main = do
  oldHome <- getEnv "HOME"
  tmp <- D.getTemporaryDirectory >>= D.canonicalizePath
  bracket (mkdtemp (tmp </> "runtime-score-XXXXXX")) D.removeDirectoryRecursive $ \home ->
    bracket (setEnv "HOME" home) (const (setEnv "HOME" oldHome)) $ \_ -> do
      stream <- startStream defaultConfig{cCtrlListen=False,cEnableLink=False,cVerbose=False} []
      bracket (R.newRuntime stream) R.stopRuntime $ \runtime -> do
        let tick = P.identityG stream
            policy = V.VoicePolicy [1] 1 [] [1]
            install token movements placements = R.activate runtime token movements placements "Demo" ["Beat"] policy
                R.defaultPolicyG R.plainFinishG R.firstFollowG
            ms = [movement "Example" 0 "bd"]
            placements = [("Example",P.at 2 0)]
            section = R.section runtime
            native = streamReplace stream "2" (s "cp")
        native
        streamAll stream rev
        transformed <- R.beginCandidate runtime
        reject (install transformed ms placements)
        streamAll stream id
        before <- tick
        a <- R.beginCandidate runtime
        first <- install a ms placements
        tick >>= check "passive activation preserves native identity" . (==before)
        reject (install a ms placements)
        let h = R.handle first 0
            savedPlacement = R.at 2 h
        b <- R.beginCandidate runtime
        reject (install b [movement "Broken" 0 (error "bad pattern")] [("Broken",P.at 0 0)])
        tick >>= check "failed candidate preserves native state" . (==before)
        let installWith token movements ps title lanes follow = R.activate runtime token movements ps title lanes policy
              R.defaultPolicyG R.plainFinishG follow
        badIndex <- R.beginCandidate runtime
        reject (installWith badIndex ms placements "Bad" ["Beat"] (\_ _ _ -> 999))
        badFollow <- R.beginCandidate runtime
        reject (installWith badFollow ms placements "Bad" ["Beat"] (\_ _ _ -> error "invalid follow"))
        badLabel <- R.beginCandidate runtime
        reject (installWith badLabel ms placements "Bad" [replicate 257 'x'] R.firstFollowG)
        tick >>= check "invalid metadata candidates preserve native identity" . (==before)
        R.inMovement h (section "A" (["bd"] :: [Pattern String]))
        R.hush runtime
        native
        streamAll stream rev
        transformedReload <- R.beginCandidate runtime
        reject (install transformedReload ms placements)
        streamAll stream id
        c <- R.beginCandidate runtime
        second <- install c ms placements
        reject (R.inMovement h (section "A" (["hh"] :: [Pattern String])))
        reject (section "Example" savedPlacement :: IO ())
        let h2 = R.handle second 0
        R.inMovement h2 (section "A" (["hh*2"] :: [Pattern String]))
        R.inMovement h2 (R.instrument 1 (s . flip lane snd))
        tracks <- readMVar (sPMapMV stream)
        check "lexical child and instrument edit" (M.member "1" tracks && M.member "2" tracks)
        d <- R.beginCandidate runtime
        reject (install d ms placements)
        R.hush runtime
        section "Example" (R.at 2 h2)
        edited <- readMVar (sPMapMV stream)
        check "parent starts if scope is current" (M.member "1" edited)
        done <- newEmptyMVar
        _ <- forkFinally (R.inMovement h2 (section "A" (["hh*4"] :: [Pattern String]))) (putMVar done)
        R.inMovement h2 (R.instrument 1 (s . flip lane snd))
        outcome <- takeMVar done
        check "concurrent edit succeeds" (either (const False) (const True) outcome)
        final <- readMVar (sPMapMV stream)
        check "serial edits retain latest child" (maybe False ((==4) . length . P.onsetsG M.empty 2 . psPattern) (M.lookup "1" final))
        let guarded score = Pattern (\st ->
              if length (queryArc (lane score snd) (Arc 0 1)) == 3 && start (arc st)<6 && stop (arc st)>5
              then error "masked late dependency" else query (s (lane score snd)) st) Nothing Nothing
        R.inMovement h2 (R.instrument 1 guarded)
        streamReplace stream "1" silence
        let comp = R.composition second
            snapshot = readMVar (P.installedG comp)
            scoreCount (Just (P.InstalledScore _ _ set)) =
              length (queryArc (lane (P.scoresG set M.! 0) snd) (Arc 0 1))
            scoreCount Nothing = 0
        saved <- tick
        savedClaims <- snapshot >>= P.stableG
        reject (R.inMovement h2 (section "A" (["hh*3"] :: [Pattern String])))
        reject (R.inMovement h2 (section "A" ([error "bad row"] :: [Pattern String])))
        tick >>= check "rejected masked and malformed edits preserve native identity" . (==saved)
        snapshot >>= P.stableG >>= check "rejected edits preserve claims" . (==savedClaims)
        snapshot >>= check "rejected edits preserve score" . (==4) . scoreCount
        R.inMovement h2 (R.instrument 1 guarded)
        rejoined <- readMVar (sPMapMV stream)
        check "rejoin uses uncorrupted score" (maybe False ((==4) . length . P.onsetsG M.empty 2 . psPattern) (M.lookup "1" rejoined))
        R.hush runtime
        R.resetG runtime
        values <- P.readGState stream
        check "short voice policy preserves neutral feedback slots"
          (length (V.controlValuesG policy 0 (State (Arc 0 1) values))==24)
        -- Extend a parent beyond its previously validated interval after an
        -- edit removed the invalid *written* column. Neither a silent written
        -- instrument nor its replacement ever queries that column to render.
        let delayedRaw = Pattern (\st ->
              if start (arc st)<24 && stop (arc st)>23
              then error "late written raw column" else query (pure "ignored") st) Nothing Nothing
            maskedMovement = (movement "Masked" 0 delayedRaw) {P.movementVoicesG=[const silence]}
        e <- R.beginCandidate runtime
        masked <- install e [maskedMovement] [("Masked",P.only 1 2 6 0)]
        let maskedHandle = R.handle masked 0
            maskedInstalled = P.installedG (R.composition masked)
        R.inMovement maskedHandle (section "A" (["safe"] :: [Pattern String]))
        section "Masked" (R.only 1 2 6 maskedHandle)
        maskedBefore <- tick
        maskedClaims <- readMVar maskedInstalled >>= P.stableG
        reject (section "Masked" (R.only 1 2 26 maskedHandle) :: IO ())
        tick >>= check "rejected extended parent preserves stream" . (==maskedBefore)
        readMVar maskedInstalled >>= P.stableG >>= check "rejected extended parent preserves claims and set" . (==maskedClaims)
        Just (P.InstalledScore _ _ maskedSet) <- readMVar maskedInstalled
        check "rejected extended parent retains edited score and old placements"
          (P.placementsG maskedSet==[("Masked",P.only 1 2 6 0)] &&
            map value (queryArc (lane (P.scoresG maskedSet M.! 0) snd) (Arc 0 1))==["safe"])
        R.hush runtime
        let lateFollow _ sched t
              | t > 1000 = error "out of preview"
              | t >= 23 && sched t 1 >= 0 = 999
              | otherwise = sched t 1
        late <- R.beginCandidate runtime
        followScore <- installWith late ms [("Example",P.only 1 2 6 0)] "Finite" ["Beat"] lateFollow
        let followHandle = R.handle followScore 0
            followComp = R.composition followScore
            written = P.writtenSetG (P.movementsG followComp) (P.writtenPlacementsG followComp) Nothing
        check "outside finite preview uses safe first anchor" (R.followFor (R.projection followScore) written 9999==(0,0))
        section "Example" (R.only 1 2 6 followHandle)
        followBefore <- tick
        followClaims <- readMVar (P.installedG followComp) >>= P.stableG
        reject (section "Example" (R.only 1 2 26 followHandle) :: IO ())
        tick >>= check "invalid late follow preserves stream" . (==followBefore)
        readMVar (P.installedG followComp) >>= P.stableG >>= check "invalid late follow preserves claims" . (==followClaims)
        R.hush runtime
        let twoRows = (movement "Loop" 0 "bd") {P.movementScoreG=Phrase 4 [("A","bd"),("B","cp")]}
            loopFollow _ sched t | t==0 && sched t 1==1 = 999
                                 | otherwise = sched t 1
        loopToken <- R.beginCandidate runtime
        looping <- installWith loopToken [twoRows] [("Loop",P.at 0 0)] "Loop" ["Beat"] loopFollow
        let loopHandle = R.handle looping 0
            loopComp = R.composition looping
        R.inMovement loopHandle (R.instrument 1 (s . flip lane snd))
        loopBefore <- tick
        loopClaims <- readMVar (P.installedG loopComp) >>= P.stableG
        reject (R.inMovement loopHandle (R.loopSection "B"))
        tick >>= check "invalid loop follow preserves stream" . (==loopBefore)
        readMVar (P.installedG loopComp) >>= P.stableG >>= check "invalid loop follow preserves claims" . (==loopClaims)
        R.hush runtime
        putStrLn "PASS runtime staged activation, native preservation, generation, lexical edits, parent and concurrency"
