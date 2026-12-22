# tidal-groove

Haskell modules for writing and performing TidalCycles arrangements. Define a score as tracks, timed windows and phrase variations, then use live controls to change how the score plays.

## Try it locally

Use GHC 9.6.7 with Tidal 1.10.3 and tidal-core 1.10.2 available to GHC. Run these commands from the repository root. The examples and checks use pattern queries or streams with no audio targets, Link or control listener.

```sh
runghc Example.hs
runghc Effects.hs
runghc Check.hs
runghc Reuse.hs
runghc Trio.hs
ghci -ignore-dot-ghci -v0 -ghci-script TrioSheetTest.ghci
runghc TimelinePublisherTest.hs
```

[Example.hs](Example.hs) prints the hits in a phrase under different controls. [Reuse.hs](Reuse.hs) shows a complete two-track arrangement and checks how edits affect playback. [Trio.hs](Trio.hs) is an independent two-section, three-instrument composition using the same interactive score API as larger works.

## Follow a score in Pulsar

[TimelinePublisher.hs](TimelinePublisher.hs) publishes score data for [Pulsar Tidal Groove](https://github.com/kasparsj/pulsar-tidal-groove). A composition supplies its stream, musical windows, positions, anchors, written references and transport descriptor. `compositionFrameG` combines these with the shared control feedback, onset positions and score/native/off ownership from the publisher snapshot. Use `applyControlsG` for XY edits and control reset. Pass the session’s `installedG` tracker to `startPublisher` and stop the publisher when the session ends.

[TimelinePublisherTest.hs](TimelinePublisherTest.hs) demonstrates registration and teardown using a synthetic score. See the [publisher requirements](https://github.com/kasparsj/pulsar-tidal-groove/blob/main/docs/boot-integration.md) and [protocol](https://github.com/kasparsj/pulsar-tidal-groove/blob/main/docs/arrangement.md) for supported package versions and the data format.

## Write and edit a section-first score

Declare a row vocabulary, a parser for a complete named row, a list of raw row patterns for validation, and the cycle offsets at which patterns should be previewed. Give `Performance.newComposition` a `ScoreSpec` containing these functions and offsets, the written `Phrase`, ordered instrument functions, a renderer, and a control reset function.

Start a GHCi session from the engine directory for this interactive software rehearsal. It uses stock Tidal and a no-target stream. Enter each multiline definition between the GHCi delimiters shown.

```haskell
:set -XOverloadedStrings
:load Performance.hs
import qualified Performance as P
import Groove (Phrase(..), lane)
import Sound.Tidal.Context
tidal <- startStream defaultConfig{cCtrlListen=False,cEnableLink=False,cVerbose=False} []
let d2 = streamReplace tidal "2"
:{
let row :: String -> [Pattern String] -> Either String (String,[Pattern String])
    row name cells = if length cells == 3 then Right (name,cells) else Left "Expected three parts"
    sheet :: Phrase (String,[Pattern String])
    sheet = Phrase 4 [("A",["bd","cp","hh"]),("B",["bd*2","~","hh*4"])]
    voices = [\score -> s (lane score ((!! i) . snd)) | i <- [0..2]]
    spec = P.ScoreSpec fst row (map s . snd) [0]
:}
trio <- P.newComposition tidal spec sheet voices (P.renderPhrase voices) (const (return ()))
:{
let section = P.section trio
    instrument = P.instrument trio
    loopSection = P.loopSection trio
    returnToScore = P.returnToScore trio
    restoreWritten = P.restoreWritten trio
    hush = P.hush trio
:}
```

Construction validates the written score and leaves the stream silent. Evaluate these paragraphs individually.

```haskell
section "B" ["bd","sn*3","hh*2"]

instrument 1 $ \score -> s (lane score ((!! 0) . snd))

instrument 2 $ \score -> s (lane score ((!! 1) . snd))

instrument 3 $ \score -> s (lane score ((!! 2) . snd))

d2 silence

section "B" ["bd*3","sn*2","hh*4"]

loopSection "B"

instrument 2 $ \score -> s (lane score ((!! 1) . snd))

returnToScore

restoreWritten

hush
```

- A section edit changes the named row and updates all current score followers. Any native track, including a native silence pattern, remains independent until its corresponding instrument paragraph is evaluated again.
- An instrument receives the current complete score and explicitly reconnects its numbered lane. Edits are checked before applying. Loop and return preserve edits and ownership and leave the clock alone.
- `restoreWritten` restores the authored score and instruments for current followers, resets controls and releases a loop. `hush` clears the stream and session ownership.
- `Groove.authoredScoreG` generates passive GHCi bindings from a section-first sheet given the ordered section names, instrument count, section width, row parser name, desired score and voice binding names, and source text. It compiles section and instrument paragraphs only, including multiline expressions. Transport and other paragraphs are skipped. Pass its resulting score and voice bindings to `newComposition` for validation before live edits.

## Write a scheduled arrangement

1. Project a column of a `Groove.Phrase` with `lane`. Supply each `Arrangement.Band` with its row labels, positive whole-cycle width, Y coordinate and one pattern per track. Y coordinates ascend from 0 to 127. Use 1–128 rows per band.
2. Give `Arrangement.arrangement` one ordered list of half-open windows per track. Window band indices start at zero. Track IDs start at one. Use valid indices for direct lookups. A scheduled anchor of −1 means silence. A policy defines protected cycles, pad constraints and selected edits.
3. Render each track with `mappedLane` using the schedule. `positions` reports scheduled and effective anchors and whether a constraint applies. Keep sounds and musical transition rules in the composition.
4. Pass one `Variation.VoicePolicy` to variation, setters, feedback and reset. Supply eight distinct ordered IDs for the controller banks, the relation lane, displacement lanes and fill lanes. The first bank controls shared values. The next two address density and repetition in the same voice order.
5. For a scheduled composition, pass a custom renderer of `SetG row` to `newComposition`. It receives the complete score, standalone/scheduled mode, section loop and instrument edits. Use `effectiveVoices` to resolve the current instrument functions and `writtenReference` to render the authored material for feedback. `startJourney` switches to the scheduled mode with the written score, claims unused lanes and existing followers, resets controls, sets the tempo and seeks to zero. Native lanes remain independent. Section loops are available in standalone mode. `currentFollow` supplies the point currently followed by the composition for the shared control bridge. The session owns score state, validation and live edits through the stream tracker. The host owns musical scheduling and publication.
