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

Declare a row vocabulary, a parser for a complete named row, a list of raw row patterns for validation, and the cycle offsets at which patterns should be previewed. A `Movement` contains a name, MIDI Y coordinate, `ScoreSpec`, written `Phrase` and ordered instruments. Give `Performance.newComposition` the ordered movements, parent placement references, renderer and control reset function.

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
let movements = [P.Movement "Trio" 0 spec sheet voices]
trio <- P.newComposition tidal movements [] (P.renderPhrase movements) (const (return ()))
:{
let section = P.childSection trio 0
    instrument = P.instrument trio 0
    loopSection = P.loopSection trio 0
    returnToScore = P.returnToScore trio 0
    restoreWritten = P.restoreWritten trio 0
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
- `Groove.authoredScoreG` generates passive GHCi bindings from a section-first sheet given the ordered section names, instrument count, section width, row parser name, desired score and voice binding names, the exact section and instrument paragraph prefixes, and source text. It compiles section and instrument paragraphs only, including multiline expressions. Transport and other paragraphs are skipped. Pass its resulting score and voice bindings to `newComposition` for validation before live edits.

## Nest movements into a timed performance

Define each movement with its own section and instrument paragraphs, using the same ordered lane IDs. For example, with three movements keyed zero through two:

```haskell
section "Opening" (P.at 0 0)

section "Middle" (P.stagger [16,18,14] 32 1)

section "Closing" (P.only 2 28 40 2)
```

`authoredPlacementsG` passively collects these parent paragraphs into a reference list. Use `P.section composition 0` with a polymorphic `SectionInput` constraint for a shared artist-facing section function. Bind `P.childSection composition key` and `P.instrument composition key` for explicitly scoped movements. Movement keys start at zero and lane IDs at one.

Parent references determine entrance times, explicit final cutoffs and per-lane handovers. A later entrance truncates its predecessor on that lane. Phrases retain their absolute cycle phase across windows. The first evaluated parent call activates the complete written schedule with the evaluated change, and subsequent calls replace a single placement. Evaluate an instrument following hush to rehearse its movement independently. Tempo and clock are explicit Tidal commands.

`windowsG` compiles and validates parent intervals. `scheduleG` resolves the current movement and loop or parent schedule. `renderPhrase` supports simple nested scores, and a custom renderer may use `Arrangement.arrangement`, `mappedLaneWith` and `positionsWith` for selected-anchor effects and protections. `effectiveVoices` resolves per-movement overrides, `writtenReference` renders authored material inside current placement windows, and `currentFollow` supplies live control feedback. A rejected edit preserves playback and claims. Parent startup leaves native lanes untouched; deliberate instrument evaluation reclaims its own lane.
