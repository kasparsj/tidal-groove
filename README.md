# tidal-groove

Reusable section-first TidalCycles scores, live editing, movement schedules,
native takeover and Timeline publishing. The same vocabulary works for any
composition, whether rehearsing one movement or performing a parent schedule.

## Rehearse a score

Load the engine once alongside native Tidal. The independent [Trio score](examples/trio)
uses only its own typed declarations and the generic vocabulary. In a normal
boot with the engine installed, open it silently:

```haskell
:cmd openScore "path/to/tidal-groove/examples/trio"
```

Open [01-trio.tidal](examples/trio/01-trio.tidal), set the desired tempo
explicitly in the parent and evaluate each paragraph you want. For example:

```haskell
inMovement trio $
  section "B" [Beat "bd", Clap "sn*3", Hat "hh*2"]

inMovement trio $
  instrument 1 $ \score -> s (lane score beat)

inMovement trio $
  instrument 2 $ \score -> s (lane score clap)

d2 silence

inMovement trio $
  section "B" [Beat "bd*3", Clap "sn*2", Hat "hh*4"]

inMovement trio $
  instrument 2 $ \score -> s (lane score clap)
```

Each child paragraph has its own lexical movement handle. There is no
current-tab or current-movement selector: jumping between movements with
overlapping row names and instrument IDs is unambiguous. A section changes
only its row and updates the current score followers. A native pattern,
including native silence, remains independent until an instrument explicitly
rejoins that lane using the latest score.

```haskell
inMovement trio $ loopSection "B"

inMovement trio $ returnToScore

inMovement trio $ restoreWritten

showAnchorsG trio

hush
```

The loop and return preserve edits, controls and native ownership; neither
moves the clock. Restore resets to the written score for followers and
releases controls and loops. Hush clears all streams and score ownership;
manual one-shots may have their own artist stop cues.

## Author a composition

A directory contains a parent `performance.tidal` and ordered numbered
movement sheets (`01-name.tidal`, `02-name.tidal`, etc.). No artwork-specific
engine or GHCi loader is required.

In the parent, declare typed named row cells, a row record, a row parser
returning `Either String row`, the raw patterns to validate, and a
`compositionPolicy` paragraph. Write the actual expressions and typed
declarations in these sheets, not in auxiliary bindings or duplicated
schedules. `openScore` collects ordinary monomorphic `data` / `newtype` /
`type` declarations and simple named `let` definitions at paragraph level;
indent continuation lines under each `let`. Use distinct field names across record constructors.
Record construction, selectors and updates work in live paragraphs.
The row parser must preserve the written section name. The loader generates generation-scoped names for
the typed declarations and exposes their original selectors, constructors
and helpers only after validation. Functions must not shadow runtime and
transport vocabulary or rely on declarations from a previous composition.
Use qualified `A.` and `P.` for reusable engine callbacks as needed.

Each movement declares its lexical handle, display name, MIDI Y coordinate,
section width, row-label function, row parser and raw row validation function:

```haskell
movement "trio" "Trio" 0 4 trioName trioRow trioRaw
```

Follow it with named section paragraphs and numbered instrument paragraphs
(as above). All movements use the same lane count. Names and section counts
are discovered from the written paragraphs. The minimal independent parent
policy is:

```haskell
compositionPolicy "Trio" ["Beat","Clap","Hat"] trioVoices defaultPolicyG plainFinishG firstFollowG
```

A policy may supply custom protected schedule/XY selection behavior, lane
effects and a feedback anchor without replacing the engine renderer. The
`Runtime` module defines these callbacks. Its publisher automatically
derives lane labels, anchor widths, schedule runs and transport descriptions
from the chosen score and current edits.

Write exactly one bare parent section per movement in numbered order, with
that movement's own handle:

```haskell
section "Opening" (at 0 opening)

section "Middle" (stagger [16,18,14] 32 middle)

section "Closing" (only 2 28 40 closing)
```

A later entrance truncates its predecessor on that lane; phrases retain
absolute cycle phase. The first evaluated parent call activates the complete
written schedule, and subsequent calls edit its individual placements.
Evaluate an instrument after hush to rehearse just its movement. Tempo and
optional reset are ordinary native Tidal commands; loading is passive and
does not execute them, manual one-shots, controller gestures, or native
patterns. Loading a new score while a score is installed requires hush.
An invalid candidate or edit leaves the previous committed state and native
tracks unchanged; a successful replacement invalidates old movement handles.

## Engine startup and no-output tests

For artist boot, set `TIDAL_WORKSPACE_ROOT` to the directory containing the
sibling repositories. Before creating the stream, BootTidal runs [Boot.ghci](Boot.ghci).
GHCi loads `Runtime` and `ScoreLoader` and resolves their imports. After the stream
and shared scripts are ready, [ScoreRuntime.ghci](ScoreRuntime.ghci) binds the
score commands to that stream. Use `inMovement` for score edits. Tidal’s
`within (0, 0.5) (fast 2)` remains available for pattern transformations.

Use GHC 9.6.7 with Tidal 1.10.3 and tidal-core 1.10.2 available to GHC. The
following bootstrap shows the generic startup without an artwork or audio
targets (from this repository's directory):

```haskell
:set -XOverloadedStrings
:load Runtime.hs ScoreLoader.hs
:module Prelude
import Sound.Tidal.Context
tidal <- startStream defaultConfig{cCtrlListen=False,cEnableLink=False,cVerbose=False} []
:script ScoreRuntime.ghci
:cmd openScore "examples/trio"
```

One boot-owned publisher is installed via `ScoreRuntime.ghci`, never one
publisher per open composition. Run lifecycle tests under a disposable HOME
(and point `GHC_ENVIRONMENT` to the intended existing package environment)
to keep discovery artifacts separate from the artist's active session.
Stop the test runtime with `Runtime.stopRuntime grooveRuntime`.

```sh
runghc Example.hs
runghc Effects.hs
runghc Check.hs
runghc Reuse.hs
runghc Trio.hs
bash test-score-sheet.sh
runghc RuntimeTest.hs
runghc TimelinePublisherTest.hs
```

The Trio sheet gate resolves the caller's GHC package environment, invokes
the real GHCi script under a fresh HOME, and rejects output other than its
exact intentional diagnostic sequences and PASS marker. It deliberately
attempts invalid candidate declarations, a free reference to a prior score
alias, an invalid pattern and an active replacement; expect the labeled rejection
diagnostics and the final PASS marker. It exercises both single-line and
multiline score paragraphs, silent loading, failure isolation, explicit
rejoin and stale-handle rejection.

See the [publisher requirements](https://github.com/kasparsj/pulsar-tidal-groove/blob/main/docs/boot-integration.md)
and [protocol](https://github.com/kasparsj/pulsar-tidal-groove/blob/main/docs/arrangement.md)
for the supported package versions and the data format.
