# tidal-groove

Haskell modules for writing and performing TidalCycles arrangements. Define a score as tracks, timed windows and phrase variations, then use live controls to change how the score plays.

## Try it locally

Use GHC 9.6.7 with Tidal 1.10.3 and tidal-core 1.10.2 available to GHC. Run these commands from the repository root. The examples and checks use pattern queries or streams with no audio targets, Link or control listener.

```sh
runghc Example.hs
runghc Effects.hs
runghc Check.hs
runghc Reuse.hs
runghc TimelinePublisherTest.hs
```

[Example.hs](Example.hs) prints the hits in a phrase under different controls. [Reuse.hs](Reuse.hs) shows a complete two-track arrangement and checks how edits affect playback.

## Follow a score in Pulsar

[TimelinePublisher.hs](TimelinePublisher.hs) publishes score data for [Pulsar Tidal Groove](https://github.com/kasparsj/pulsar-tidal-groove). A composition supplies its own descriptor, sampler and command handlers. It owns the stream, tracks the installed score and stops the publisher when the session ends.

[TimelinePublisherTest.hs](TimelinePublisherTest.hs) demonstrates registration and teardown using a synthetic score. See the [publisher requirements](https://github.com/kasparsj/pulsar-tidal-groove/blob/main/docs/boot-integration.md) and [protocol](https://github.com/kasparsj/pulsar-tidal-groove/blob/main/docs/arrangement.md) for supported package versions and the data format.

## Write a composition

1. Project a column of a `Groove.Phrase` with `lane`. Supply each `Arrangement.Band` with its row labels, positive whole-cycle width, Y coordinate and one pattern per track. Y coordinates ascend from 0 to 127. Use 1–128 rows per band.
2. Give `Arrangement.arrangement` one ordered list of half-open windows per track. Window band indices start at zero. Track IDs start at one. Use valid indices for direct lookups. A scheduled anchor of −1 means silence. A policy defines protected cycles, pad constraints and selected edits.
3. Render each track with `mappedLane` using the schedule. `positions` reports scheduled and effective anchors and whether a constraint applies. Keep sounds and musical transition rules in the composition.
4. Pass one `Variation.VoicePolicy` to variation, setters, feedback and reset. Supply eight distinct ordered IDs for the controller banks, the relation lane, displacement lanes and fill lanes. The first bank controls shared values. The next two address density and repetition in the same voice order.
5. `Performance.playG` takes the policy, existing stream, cycles per second and tracks. It resets controls, sets tempo, installs tracks and seeks to zero. Hosts use `rewriteTrackedG` with `FollowG` for section edits, `ClaimG i` to reconnect a voice, and `StartG` to claim unused lanes while keeping native tracks independent. `guardedEditG` stages control edits against a sampled stream identity. Use only state setters or seek in that callback while stream locks are held. The host owns session authorization and publication.
