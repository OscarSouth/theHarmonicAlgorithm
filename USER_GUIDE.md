# The Harmonic Algorithm — User Guide

This is the guide to read. [`live/USER_GUIDE.tidal`](live/USER_GUIDE.tidal) is the same guide to play: the same sections and the same examples, in the same order, to be run a block at a time in TidalCycles. Every example ends on a launcher. Coming back to one later, run §0 and the piano of 1.1 first; `s` is always the progression you generated last, and where an example needs anything else from an earlier one it says which.

Each example here has a short video of it being run; they are added as they are recorded. Lines left in comments in the code are there to be switched in, one at a time, as the videos do.

### What has to be listening

The piano of this guide plays on one MIDI channel, `pianoChannel`, set in [§0](#0-setup-and-sound-check). Point it at any polyphonic sound: a piano, a Rhodes, a pad. Drums and the sub are on channel 10. The orchestra of [§28](#28-the-orchestra) plays on the channels of the rig the boot file declares: flute 1, oboe 2, clarinet 3, bassoon 4, horn 5, trombone 6, harp and continuo 7, timpani 8, percussion 9 and 11, and the strings on 16, with pizzicato 12, spiccato 13, marcato 14 and legato 15.

### The graph

Generation draws on a graph of harmonic transitions learned from 8,441 classical pieces by 488 composers and 2,614 jazz tunes, with every composer listed in the [Composer Catalogue](documents/COMPOSERS.md). Load it once from the release, as the README's [Add the composer graph](README.md#2-add-the-composer-graph) describes, and start it before you begin:

```bash
docker compose up -d neo4j
```

Without the graph, `seek "none"` runs every classical example on the built-in fallback. The jazz generation of [§26](#26-jazz-changes) needs the graph.

### Setup

You need [Haskell Stack](https://docs.haskellstack.org/en/latest/install_and_upgrade/), [TidalCycles](https://tidalcycles.org/) with SuperCollider and SuperDirt, and TidalCycles booted with [`live/BootTidal.hs`](live/BootTidal.hs). The README's [Installation](README.md#installation) has the steps and the scripts that do them. Every MIDI line here goes to a SuperDirt target named `thru`, which [`live/superdirt_startup.scd`](live/superdirt_startup.scd) binds to the first MIDI output on its list; with SuperDirt started some other way, add the target yourself (`~dirt.soundLibrary.addMIDI(\thru, yourMIDIOut)`).

### Not in this guide

Controllers (the MPC pads and touch strip, the Q-Link bridge), the AIRA layers, and the sound modules themselves belong to one studio and have their own documents: [The Live Environment](documents/LIVE_ENVIRONMENT.md), [Algorithmic Orchestration](documents/ALGORITHMIC_ORCHESTRATION.md) and [NanoSynth](documents/NANOSYNTH.md).

___

## 0. Setup and sound check

Three things have to be there before anything musical: the MIDI channel, the library and the graph.

### 0.1 A note and a progression

If you hear a middle C, the channel is right. The banner "theHarmonicAlgorithm V3 boot complete." in the console means the library loaded. If four bars print, the graph is up; an error about a connection means Neo4j is not running.

```haskell
tempo = 90
pianoChannel = 7       -- the MIDI channel of your piano sound

once $ note "0" # ch pianoChannel # legato 0.9   -- one middle C: the channel is right

s <- lead "C maj" >>= -- start on C major
  \start
  -> seek "*"   -- "none" if the graph is not running
  $ cue start
  $ len 4
  $ entropy 0.5
  $ gen         -- four bars printed: the graph answered
```

___

## 1. A first progression

A starting chord, a length and an entropy value are all it takes to generate a progression. A piano and a launcher play it.

### 1.1 Four bars, and play them

The piano is two hands and a pedal. Each hand is an `arrange` line, and what it plays is written as chord degrees, so `"[0 1 2 3]/2"` is the four lowest notes of whatever chord is sounding, twice a bar. One cycle is one beat here, which is why a pattern that lasts a bar carries `/4`.

The launcher is the same in every example of this guide. `k` puts the progression in time, here one bar to a chord. Leave `f` and `d` as they are for now: `f` is where swing goes, and `d` scales the level of everything. Each instrument is a line in the list, and commenting a line out mutes it. The `T` in each piano line means the chord itself; [§24](#24-three-layers) has the other layers.

The progression is kept in `s` in every example. That takes the name from Tidal's own `s`, so in these sessions the sample parameter is written `sound`.

<!-- video 1.1: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="Four bars, and play them" width="540"></a> -->

```haskell
 -- PIANO INTERFACE
grnd f k d = p "piano" $ do
  let o = ch pianoChannel
  f
    $ stack [silence
       -- --
      ,arrange (0,1) k (-9,9) T flow (overlapF 0) ["~"    -- THE RIGHT HAND
        ,"[0 1 2 3]/2"                                    -- chord arpeggiation
      ]# o |* vel 0.8 |+ oct 1
       -- --
      ,arrange (0,1) k (-9,9) T grid (overlapF 0) ["~"    -- THE LEFT HAND
        ,"[0]/4"                                          -- bass tone
      ]# o |* vel 0.6 |- oct 1
       -- --
      ,ped "[1@7 0]/4" # o                                -- sustain pedal, released at end of bar
       -- --
    ]# legato 0.99 |* vel d

 -- GENERATE A PROGRESSION
s <- lead "C maj" >>= -- start on C major
  \start
  -> seek "*"   -- use combined graph of all composers
  $ cue start
  $ len 4       -- generate a 4 bar progression
  $ entropy 0.4 -- entropy set to moderate
  $ gen

 -- LAUNCHER
do
  let
    f = id                                     -- done to every line: here, nothing
    -- f = id . swing8 0.62                    -- the eighths swung
    d = (* 1)                                  -- the level of everything
    k = iK tempo [at 0 1 1 s] (rep s 1)        -- the progression in time: a bar to a chord
    -- k = iK tempo [at 0 1 1 s] (rep s 0.5)   -- half a bar to a chord
  putStrLn "LAUNCH ¬¬"
  print s
  mapM_ id [launch, setbpm tempo               -- launch quiets what was playing
    ,display "" k                              -- the bar and its harmony, in the monitor window (Section 15)
    ,grnd f k $ d 0.9                          -- the piano, at its own level
    ]
```

Run the generation again for another four bars, then the launcher again. Change the right hand to `"[0 1 2 3 4 5 6 7]/2"` for twice the notes, or `"[0 2 1 3]/2"` for another shape, and swing it by switching the `f` lines. In the printed grid a bar that repeats the one before it is written `%`, as on a chart.

___

## 2. The chain

Each line of the chain is one decision about the progression: where it starts, how long it is, how far it strays.

### 2.1 The starting chord

`lead` reads a root and a quality, and a number in brackets for the step, in semitones, that arrived at it. Take the `cue` line out and the first chord is chosen for you.

<!-- video 2.1: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="The starting chord" width="540"></a> -->

```haskell
s <- lead "C maj" >>=         -- a root and a quality
-- s <- lead "E min" >>=
-- s <- lead "Bb 7 (7)" >>=   -- a dominant, arrived at by a rising fifth
  \start
  -> seek "*"
  $ cue start                 -- take this line out and the first chord is chosen for you
  $ len 4
  $ entropy 0.4
  $ gen
```

Start a second progression on the last chord of the first and play one after the other ([§14](#14-form-and-kinetics)). `lead'` takes the notes themselves: `lead' "Eb Gb Bb Db"`.

### 2.2 Length and entropy

`len` is the number of bars. `entropy` is how far from the obvious each choice goes: the candidates for a bar are ranked, most travelled first, and ten times the entropy is the rank the choice is aimed at. It is a weighted draw, so `0.1` mostly lands in the first two or three and `0.9` around the ninth.

<!-- video 2.2: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="Length and entropy" width="540"></a> -->

```haskell
s <- lead "C maj" >>=
  \start
  -> seek "*"
  $ cue start
  $ len 4          -- bars
  -- $ len 8
  $ entropy 0.1    -- low: stays near the most travelled continuations
  -- $ entropy 0.9 -- high: ten times the value is the rank it aims at among the candidates
  $ gen
```

Generate several times at each setting, and go past 1: `1.5` aims at about the fifteenth choice. Low entropy with a blend of two composers ([§5](#5-composers)) is a good place to start.

___

## 3. What the generator saw

A prime on the generator prints how each bar was chosen.

### 3.1 Reading gen'

`gen'` prints a line for each bar: where the root went, how many candidates there were, which chord was taken and its place in the ranking. `gen''` adds the arithmetic behind it.

<!-- video 3.1: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="Reading gen'" width="540"></a> -->

```haskell
s <- lead "C maj" >>=
  \start
  -> seek "*"
  $ cue start
  $ len 4
  $ entropy 0.5
  $ gen'           -- each bar as it is chosen
  -- $ gen''       -- and the arithmetic behind it

 -- A bar of what gen' prints:
 --
 --   3: C → A  [651G/660F]  desc 3 → D min_2ndInv  [graph] γ=7
 --      Candidates: A maj_1stInv | A maj | A maj | A maj_2ndInv | A dim | A min
 --
 --   C → A            the root goes from C to A
 --   [651G/660F]      651 candidates from the graph, 660 from the fallback
 --   desc 3           down three semitones
 --   D min_2ndInv     the chord chosen over that bass
 --   [graph] γ=7      it came from the graph; 7 is its place in the ranked list, counting from 0
 --   Candidates       the six best of the source it came from, shown on the root that was chosen
```

Leave the prime on while you narrow the harmonic space in [§4](#4-narrowing-the-harmonic-space) and watch the candidate count fall. `genGrid` in the place of `gen` repeats the starting chord for every bar.

___

## 4. Narrowing the harmonic space

A context says what the harmony may be made of. It is built upward from `hContext`, which allows everything, and given to the generator by `tonal`.

### 4.1 Key and inversions

`hcKey` is a key signature: `"0#"` is C major and A minor, `"1#"` G major, `"2b"` B flat major. `invSkip 1` asks for at least one chord in root position between any two inversions.

<!-- video 4.1: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="Key and inversions" width="540"></a> -->

```haskell
ctx = invSkip 1         -- no consecutive inversions
  $ hcKey "0#"          -- C major / A minor
  -- $ hcKey "1#"       -- G major / E minor
  $ hContext

s <- lead "C maj" >>=
  \start
  -> seek "*"
  $ cue start
  $ tonal ctx           -- only chords that fit the context
  $ len 4
  $ entropy 0.4
  $ gen'
```

Try the key of a piece you are playing along to, then add the falling roots of 4.2 to it. A starting chord from outside the key is kept, and a warning is printed.

### 4.2 Roots and their direction

`hcRoots` names the notes a root may be, as a key or as a list. The word after them is a direction: `fall1` takes the next allowed note down at every bar, `rise1` the next up.

<!-- video 4.2: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="Roots and their direction" width="540"></a> -->

```haskell
ctx = invSkip 1
  $ hcKey "0#"
  $ hcRoots "0# fall1"       -- roots descend diatonically
  -- $ hcRoots "0# rise1"    -- or climb
  -- $ hcRoots "C F G"       -- or keep to these three
  $ hContext

s <- lead "C maj" >>=
  \start
  -> seek "*"
  $ cue start
  $ tonal ctx
  $ len 4
  $ entropy 0.4
  $ gen'
```

The number counts notes of the allowed set, so `fall2` skips one. A list takes turns: `"0# fall<3 2 1>"` goes three down, then two, then one, and so on. With commas, `"0# fall<1,2>"`, each bar takes one of them at random, and a `?` at the end, `"0# fall1?"`, applies the rule on about half the bars.

### 4.3 Pedal and drift

`hcPedal` holds a note through every chord, and with a question mark only where it fits. `consonant` and `dissonant` lean the progression towards rest or towards tension as it goes.

<!-- video 4.3: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="Pedal and drift" width="540"></a> -->

```haskell
ctx = invSkip 1
  $ hcPedal "C"         -- a C in every chord
  -- $ hcPedal "C?"     -- a C wherever one fits
  $ consonant           -- settling as it goes
  -- $ dissonant        -- or tightening
  $ hContext

s <- lead "C maj" >>=
  \start
  -> seek "*"
  $ cue start
  $ tonal ctx
  $ len 8
  $ entropy 0.4
  $ gen
```

Put a pedal under the falling roots of 4.2 for a line that moves against a held note. Under the form of [§14](#14-form-and-kinetics) the held note shows most where the texture is thin.

### 4.4 Overtones and a tuning

`hcOvertones` limits the harmony to what a set of strings can sound as natural harmonics: each string gives its own note, its fifth and its major third. A prime after a string name is the string alone. With a tuning in the context `gen'` prints, beside each chord tone, the strings that sound it: `B: E2/G3` is the fifth over the E string or the major third over the G. This is where the project began, on the harmonics of a bass instrument.

<!-- video 4.4: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="Overtones and a tuning" width="540"></a> -->

```haskell
ctx = invSkip 1
  $ hcOvertones "E A D G"          -- the notes these four strings sound as harmonics: root, fifth, third
  -- $ hcOvertones "E' A' D' G'"   -- a prime is the string alone
  $ hContext

s <- lead "G maj" >>=
  \start
  -> seek "*"
  $ cue start
  $ tonal ctx
  $ len 4
  $ entropy 0.4
  $ gen'               -- each chord tone with the strings that sound it. B: E2/G3 is the fifth over
                       -- the E string or the third over the G: 1 the string's own note, 2 its fifth, 3 its third
```

Try a dropped tuning, `hcOvertones "D A D G"`, or add `hcKey` to keep the harmonics in one key. [§21](#21-natural-harmonics) plays a progression as the harmonics themselves.

___

## 5. Composers

The graph knows who wrote what. `seek` chooses whose harmony the progression is drawn from.

### 5.1 One, a blend, all, none

Swap `"bach"` for `"debussy"`, generate again, and the same C major start goes somewhere else. Two names with numbers are a blend in that proportion, `"*"` is everyone at once, and `"none"` leaves the graph out so that only the context and the entropy shape the result.

<!-- video 5.1: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="One, a blend, all, none" width="540"></a> -->

```haskell
ctx = hContext                    -- no harmonic filters

s <- lead "C maj" >>=
  \start
  -> seek "bach"
  -- -> seek "debussy"
  -- -> seek "bach:3 debussy:2"   -- a blend, in proportion
  -- -> seek "*"                  -- everyone
  -- -> seek "none"               -- no graph: the fallback alone
  $ cue start
  $ tonal ctx
  $ len 4
  $ entropy 0.2
  $ gen'
```

Names are not case sensitive, and the [Composer Catalogue](documents/COMPOSERS.md) lists every one. Keep the entropy low while you compare, so that each composer's most travelled paths are what you hear.


___

## 6. The best of several

`attempt` generates a progression several times over and keeps the one that scores best.

### 6.1 Attempt and the scoreboard

`attempt 3 12` makes up to twelve tries and stops once three of them are good enough. Each is scored on how well travelled its changes are in the graph, how its roots move and how smoothly its voices lead, and the best is kept. `viability` sets how good "good enough" is.

<!-- video 6.1: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="Attempt and the scoreboard" width="540"></a> -->

```haskell
ctx = invSkip 1
  $ hcKey "0#"
  $ hContext

s <- lead "C maj" >>=
  \start
  -> seek "*"
  $ attempt 3 12        -- up to twelve tries, stopping at three good ones
  -- $ viability 0.7    -- a higher bar for "good": 0.5 as it comes, 0 lets everything through
  $ cue start
  $ tonal ctx
  $ len 8
  $ entropy 0.6
  $ gen''               -- two primes print the scoreboard: a row a try, the one kept marked
```

With two primes on the generator the scoreboard is printed: a row for each try, its scores, and the one that was kept. Raise the entropy and more tries fall short. `attempt` goes in front of any generator in this guide, `genFrom` included; how the score is made is in the [Architecture Guide](documents/ARCHITECTURE.md).

___

## 7. Changing a few bars

`genFrom` keeps a progression and generates a run of its bars again.

### 7.1 genFrom

`genFrom s 3 4` gives back `s` with new third and fourth bars. Bars are counted from 1, and a range may run round the end: on eight bars, `7 2` is bars 7, 8, 1 and 2.

<!-- video 7.1: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="genFrom" width="540"></a> -->

```haskell
s <- lead "C maj" >>=
  \start
  -> seek "*"
  $ cue start
  $ tonal (hcKey "0#" $ hContext)
  $ len 8
  $ entropy 0.5
  $ gen

s <- seek "*" $ tonal (hcKey "0#" $ hContext) $ entropy 0.5 $ genFrom s 3 4                     -- bars 3 and 4 again, the rest as they were
-- s <- seek "*" $ tonal (hcKey "0#" $ hContext) $ entropy 0.5 $ genFrom s 7 2                  -- round the end: bars 7, 8, 1 and 2
-- s <- seek "*" $ tonal (hcKey "0#" $ hContext) $ attempt 3 12 $ entropy 0.5 $ genFrom s 3 4   -- the best of several patches
```

The new bars carry on from the bar before them, so listen to the join into the bar after, and run the line again until it is right. A patch is a run of its own and does not remember the key the progression was made in, so `tonal` is said again. `attempt` in front of `genFrom` picks the best of several patches.

___

## 8. By hand

A progression can be written out, and a generated one kept.

### 8.1 A progression written out

Chords are lists of note names, or of pitch classes if you prefer numbers. The last chord here has four notes; any size will do.

<!-- video 8.1: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="A progression written out" width="540"></a> -->

```haskell
s = prog (notesToPCs <$> -- Neapolitan cadence in C minor
  [ [C, Eb, G]           -- i   C minor
  , [Ab, C, Eb]          -- VI  Ab major
  , [Db, F, Ab]          -- bII Db major, the Neapolitan
  , [G, B, D, F]         -- V7  G dominant seventh
  ])
-- s = fromChords [[0,3,7], [8,0,3], [1,5,8], [7,11,2,5]]   -- the same four, as pitch classes
```

A sharp is a prime: `F'` is F sharp. (Inside the quoted strings of a context a sharp is `#`, and a prime after a string name means the string alone.) Change one chord and launch again, then try `rotate` and `transposeP` on it ([§9](#9-reshaping-a-progression)): they take a written progression like any other.

### 8.2 Save and recall

`save` prints a progression as a block of text that makes it again. Paste the block into a file and the progression is there in every later session, exactly as it was.

<!-- video 8.2: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="Save and recall" width="540"></a> -->

```haskell
save "cadence" s      -- prints the block below, ready to paste into a file

 -- saved 2026-12-27 · 4 bars · triad
cadence = recall "triad"
  [ "C Eb G               | = | ="   -- C min
  , "Ab C Eb (pedal)      | = | ="   -- Ab maj
  , "Db F Ab (pedal)      | = | ="   -- Db maj
  , "G B D F (pedal) flat | = | ="   -- G 7
  ]
```

A bar is a line: the chord's notes, root first, with its name beside it. `%` is the bar before again. A generation saves as its notes alone, since the rest follows from them, and what does not follow is written after the notes. This progression was written out by hand, so it stores no movement from chord to chord (`(pedal)`) and no scales over its chords (`=` is the chord itself, in the columns of the layers of [§24](#24-three-layers)); `flat` is the spelling, where the notes do not show it.

The block can be edited by hand, or written from nothing: `recall "triad" ["C Eb G", "%", "Ab C Eb", "G B D"]`.

___

## 9. Reshaping a progression

Each of these takes a progression and gives back another.

### 9.1 Rotate, excerpt, transpose, fuse

Four ways to get a new progression out of one you have. Each line is another `t`: switch one in and launch.

<!-- video 9.1: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="Rotate, excerpt, transpose, fuse" width="540"></a> -->

```haskell
s <- lead "C maj" >>=
  \start
  -> seek "*"
  $ cue start
  $ tonal (hcKey "0#" $ hContext)
  $ len 8
  $ entropy 0.4
  $ gen

t = rotate 2 s                      -- begin on its third bar
-- t = excerpt 1 4 s                -- the first four bars alone
-- t = transposeP 5 s               -- the whole of it up a fourth
-- t = fuse2 s (transposeP 7 s)     -- all of it, then all of it again a fifth up
-- t = transposeP 7 $ rotate 2 $ s  -- they chain
```

`excerpt` counts bars from 1 and takes both ends: `excerpt 3 6 s` is bars 3 to 6, and with the larger number first it runs round the end, so `excerpt 7 2 s` is bars 7, 8, 1 and 2. `fuse` takes a list of any number of progressions. What comes out is a progression like any other, so it can be saved, patched with `genFrom`, or reshaped again.

### 9.2 Interleave, repeat, move bars about

The same again for single bars: swap two, copy one over another, or lift one out and put it somewhere else. Bars are counted from 1.

<!-- video 9.2: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="Interleave, repeat, move bars about" width="540"></a> -->

```haskell
 -- (s is from 9.1)
t = interleave s (transposeP 5 s)       -- alternate bars with a copy a fourth up
-- t = expandP 2 s                      -- the whole of it, twice over
-- t = switch 2 3 s                     -- bars 2 and 3 change places
-- t = clone 1 4 s                      -- bar 1 again at bar 4
-- t = insert (extract 1 s) 4 s         -- the same in two steps: take a bar out, put it in
```

`insert` takes a bar from anywhere, so it can borrow from another progression: `insert (extract 5 other) 5 s`.

___

## 10. Voicings

The fifth word of an `arrange` line says how each chord is laid out and how it moves to the next.

### 10.1 Flow, grid and the rest

| | bass | upper voices | for |
|---|---|---|---|
| `flow` | whichever note leads best | the smoothest path through the whole progression | pads, chords |
| `grid` | the chord's own bass | smooth above it | grounded chords |
| `lite` | as the chord is spelled | as spelled, nothing smoothed | chords written by hand |
| `root` | the chord's bass note alone | | bass lines |
| `fund` | the chord's root alone, whatever the inversion | | a sub, a kick |

<!-- video 10.1: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="Flow, grid and the rest" width="540"></a> -->

```haskell
chrd f k d = p "piano" $ do
  let o = ch pianoChannel
  f
    $ stack [silence
       -- --
      ,arrange (0,1) k (-9,9) T flow (overlapF 0) ["~"       -- flow: the smoothest path, any inversion
      -- ,arrange (0,1) k (-9,9) T grid (overlapF 0) ["~"    -- grid: the chord's own bass kept at the bottom
      -- ,arrange (0,1) k (-9,9) T lite (overlapF 0) ["~"    -- lite: each chord as it comes, nothing smoothed
        ,"[0,1,2]/2"                                         -- the chord, twice a bar
      ]# o |* vel 0.8
       -- --
      ,arrange (0,1) k (-9,9) T root (overlapF 0) ["~"       -- root: the bass alone (in an inversion, not the root)
      -- ,arrange (0,1) k (-9,9) T fund (overlapF 0) ["~"    -- fund: the chord's root, whatever the inversion
        ,"[0]/4"
      ]# o |* vel 0.6 |- oct 2
       -- --
    ]# legato 0.99 |* vel d

s <- lead "C maj" >>=
  \start
  -> seek "*"
  $ cue start
  $ len 8
  $ entropy 0.5
  $ gen
```

`flow` and `grid` look at the whole progression, round the loop, before they place a note, so the last chord leads back to the first as smoothly as any other. Write a progression out by hand ([§8](#8-by-hand)) and `lite` plays it as you spelled it.

___

## 11. Which chord, when

The last word of `k` is a pattern of bar numbers: the chord in play at each moment.

### 11.1 rep and warp

`rep s 1` plays the bars in order, one bar each. `warp` takes the numbers themselves, as a pattern, and the number after the slash is how many bars the pattern lasts.

<!-- video 11.1: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="rep and warp" width="540"></a> -->

```haskell
s <- lead "C maj" >>=
  \start
  -> seek "*"
  $ cue start
  $ tonal (hcKey "0#" $ hContext)
  $ len 4
  $ entropy 0.4
  $ gen

 -- LAUNCHER
do
  let
    f = id
    d = (* 1)
    k = iK tempo [at 0 1 1 s] (rep s 1)                     -- in order, a bar each
    -- k = iK tempo [at 0 1 1 s] (rep s 2)                  -- two bars each
    -- k = iK tempo [at 0 1 1 s] (warp "[1 1 2 1]/4")       -- by number: A A B A over four bars
    -- k = iK tempo [at 0 1 1 s] (warp "[1 <2 3> 1 4]/4")   -- any pattern: bars 2 and 3 take turns
    -- k = iK tempo [at 0 1 1 s] (warp "[1 2 3 4]/8")       -- the four of them over eight bars
    -- k = iK tempo [at 0 1 1 s] (warp "[1 % 4 ~]/4")       -- as a chart writes it: % the bar before again, ~ a bar of silence
  putStrLn "LAUNCH ¬¬"
  print s
  mapM_ id [launch, setbpm tempo
    ,display "" k
    ,grnd f k $ d 0.9
    ]
```

Everything a Tidal pattern can do works here: `"[1(3,8) 2]/4"` gives the first chord a euclidean rhythm. Numbers past the end go round to the start. Two signs read as a chart writes them: `%` is the bar before again, and `~` is a bar of rest, in which every line that follows the chords is silent.

___

## 12. A pattern over the changes

A pattern longer than a chord can run on through the change, or start again in each chord.

### 12.1 arrange, arrange' and overlap

With `arrange` the pattern runs on and takes its notes from whichever chord it meets, which suits a melody. With `arrange'` the whole pattern is played inside each chord, like an arpeggiator. `overlapF 1` lends every chord the notes of the next one.

<!-- video 12.1: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="arrange, arrange' and overlap" width="540"></a> -->

```haskell
arpg f k d = p "piano" $ do
  let o = ch pianoChannel
  f
    $ stack [silence
       -- --
      ,arrange (0,1) k (-9,9) T flow (overlapF 0) ["~"       -- arrange: the pattern runs on over the changes
      -- ,arrange' (0,1) k (-9,9) T flow (overlapF 0) ["~"   -- arrange': the whole pattern inside each chord
      -- ,arrange (0,1) k (-9,9) T flow (overlapF 1) ["~"    -- overlapF 1: each chord with the next one's notes too
        ,"[0 1 2 3 4 5 6 7]/8"                               -- eight notes over two bars
      ]# o |* vel 0.8
       -- --
    ]# legato 0.99 |* vel d
```

Put `arrange'` on the right hand and an `arrange` line over it as a tune, then try `overlapF 1` on the line that crosses the bar. The `(-9,9)` is how far up and down the degrees may reach.

___

## 13. Two hands, pedal and feel

What goes round the `arrange` lines: levels, octaves, the pedal, controllers, and the `f` of the launcher.

### 13.1 Pedal, controllers, swing and touch

The right hand now plays two patterns at once, an arpeggio and a tune over it. The pedal is a pattern too, down for seven eighths of the bar and up for the last, and `cc` sends any other controller the same way. `humanise` makes the touch a little uneven, and the swing in the launcher's `f` leans every eighth.

<!-- video 13.1: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="Pedal, controllers, swing and touch" width="540"></a> -->

```haskell
hand f k d = p "piano" $ do
  let o = ch pianoChannel
  f
    $ stack [silence
       -- --
      ,arrange (0,1) k (-9,9) T flow (overlapF 0) ["~"    -- THE RIGHT HAND: every pattern in the list sounds
        ,"[0 1 [2,3]@6]/4"                                -- chord arpeggiation
        ,"[8@3 9?]/4" |- "[0 1 2 3]/4"                    -- top line melody
      ]# o |* vel 0.8 |+ humanise 0.5                     -- a little unevenness of touch
       -- --
      ,arrange (0,1) k (-9,9) T grid (overlapF 0) ["~"    -- THE LEFT HAND
        ,"[0]/4"                                          -- bass tone
      ]# o |* vel 0.6 |- oct 1                            -- oct moves a line by octaves
       -- --
      ,ped "[1@7 0]/4" # o                                -- sustain pedal, released at end of bar
      -- ,cc 1 (slow 8 $ lfo saw 0 1) # o                 -- any controller: the mod wheel, rising over two bars
       -- --
    ]# legato 0.99 |* vel d

 -- LAUNCHER
do
  let
    f = id . swing8 0.62        -- the eighths swung: 0.5 is straight, 0.667 a triplet
    -- f = id . swing16 0.57    -- the sixteenths
    -- f = id
    d = (* 1)
    k = iK tempo [at 0 1 1 s] (rep s 1)
  putStrLn "LAUNCH ¬¬"
  print s
  mapM_ id [launch, setbpm tempo
    ,display "" k
    ,hand f k $ d 0.9
    ]
```

`f` is a function on patterns, so anything of Tidal's goes there: `(# legato 0.5)`, `(0.25 ~>)`, `every 4 rev`. `pullBy` and `pushBy` lean a line ahead of the beat or behind it.

___

## 14. Form and kinetics

A form is how a piece unfolds: a list of points in time, each with a kinetics value (how much is playing), a dynamic and a progression.

### 14.1 A form in bars

The pair of numbers that opens an `arrange` line is the band of kinetics it plays in. This piano has an arpeggio that always plays, a bass that enters above 0.3 and a tune above 0.6, so the form below brings them in one by one and takes them out again. A node ramps to the next one, a primed node holds its level until the next, and the last node is where the form ends and begins again.

<!-- video 14.1: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="A form in bars" width="540"></a> -->

```haskell
tier f k d = p "piano" $ do
  let o = ch pianoChannel
  f
    $ stack [silence
       -- --
      ,arrange (0,1) k (-9,9) T flow (overlapF 0) ["~"
        ,"[0 1 [2,3]@6]/4"                                -- chord arpeggiation, always
      ]# o |* vel 0.8
       -- --
      ,arrange (0.6,1) k (-9,9) T flow (overlapF 0) ["~"
        ,"[8@3 9?]/4" |- "[0 1 2 3]/4"                    -- top line melody, above 0.6
      ]# o |* vel 0.8
       -- --
      ,arrange (0.3,1) k (-9,9) T grid (overlapF 0) ["~"
        ,"[0 3]/4"                                        -- bass tone, above 0.3
      ]# o |* vel 0.7 |- oct 1
       -- --
      ,ki (0.7,1) k $ ped "[1@7 ~]/4" # o                 -- sustain pedal down, at high kinetics only
      ,ped "[~@7 0]/4" # o                                -- lifted on the last 8th of every bar
       -- --
    ]# legato 0.99 |* vel d

s <- lead "C maj" >>=
  \start
  -> seek "*"
  $ cue start
  $ tonal (hcKey "0#" $ hContext)
  $ len 4
  $ entropy 0.4
  $ gen

form = --    ki    dyn
  [ rh   1   0.2   0.3   s   -- arpeggio alone, quiet
  , rh   5   0.5   0.6   s   -- the bass is in; ramps towards the melody
  , rh'  9   1.0   1.0   s   -- held at full: the melody is in
  , rh  17   0.3   0.4   s   -- ramp back down
  , rh  21   0.0   0.0   s   -- out, and the form begins again
  ]

 -- LAUNCHER
do
  let
    f = id . swing8 0.62
    d = (* 1)
    k = iK tempo form (rep s 1)
  putStrLn "LAUNCH ¬¬"
  print s
  mapM_ id [launch, setbpm tempo
    ,display "" k
    ,tier f k $ d 0.9
    ]
```

Move a node to another bar or change its level and launch again, or add a sixth for a second peak. Then give the sub of [§18](#18-sub-and-kick) and the drums of [§19](#19-drums) the same form.

### 14.2 Seconds, and a second progression

`at` counts seconds where `rh` counts bars, and a node can name another progression. Here the harmony changes at the peak and comes home after it.

<!-- video 14.2: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="Seconds, and a second progression" width="540"></a> -->

```haskell
sA <- seek "*" $ tonal (consonant $ hcKey "0#" $ hContext) $ len 4 $ entropy 0.3 $ gen   -- calm

sB <- seek "*" $ tonal (dissonant $ hcKey "0#" $ hContext) $ len 4 $ entropy 0.8 $ gen   -- restless

form = --    ki    dyn
  [ at   0   0.2   0.4   sA   -- at counts seconds where rh counts bars
  , at  20   0.6   0.7   sA
  , at' 30   1.0   1.0   sB   -- the other progression, at full, held
  , at  45   0.5   0.6   sA   -- home again
  , at  60   0.0   0.0   sA
  ]
```

Bars and seconds can be mixed in one form. Stretch the times and the same five nodes are a piece of five minutes.

### 14.3 A cue on the bar

`mark` places something once in every turn of the form, at a bar.

<!-- video 14.3: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="A cue on the bar" width="540"></a> -->

```haskell
form = --    ki    dyn
  [ rh   1   0.2   0.3   s
  , rh   5   0.5   0.6   s
  , rh'  9   1.0   1.0   s
  , rh  17   0.3   0.4   s
  , rh  21   0.0   0.0   s
  ]

 -- LAUNCHER
do
  let
    f = id . swing8 0.62
    d = (* 1)
    k = iK tempo form (rep s 1)
  putStrLn "LAUNCH ¬¬"
  print s
  mapM_ id [launch, setbpm tempo
    ,display "" k
    ,tier f k $ d 0.9
    ,p "cue" $ mark 9 k [silence                                        -- at bar 9, each time round the form
      ,note "[-24,-12]" # ch pianoChannel # vel 0.9 # legato 8          -- a low octave under the arrival
      ]
    ]
```

`mark'` counts seconds. A cue is not gated by the kinetics, so it lands whatever else is or is not playing: a cymbal, a sample, a program change.

___

## 15. Seeing where you are

Two lines in a launcher show the piece as it plays.

### 15.1 display and follow

`display` opens a panel in the monitor window that is rewritten at every bar: the bar and the tempo, the form's kinetics and dynamic and which way they are going, the harmony of this bar and the next, and what is sounding. The same line lights the code in the editor: the row of the form in play, the row of the chord, the launcher lines that are sounding. `follow` keeps those lines in view as the piece moves; scroll a file with the wheel and it is yours for five seconds, and at the end of the piece the view goes back to your cursor.

<!-- video 15.1: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="display and follow" width="540"></a> -->

```haskell
 -- (tier and form are from 14.1)
do
  let
    f = id . swing8 0.62
    d = (* 1)
    k = iK tempo form (rep s 1)
  putStrLn "LAUNCH ¬¬"
  print s
  mapM_ id [launch, setbpm tempo
    ,display "" k         -- the bar, the form's levels, this bar's harmony and the next, what is sounding
    -- ,display' "" k     -- the same, counting seconds
    ,follow               -- the editor keeps the line in play in view
    ,tier f k $ d 0.9
    ]
```

Leave `display` in every launcher from here on, and add `follow` when a file is longer than the screen. Both stop at the next `launch`. The panel needs the monitor window open; without it one line says so and the music plays on. `display` also sends its clock to SuperCollider, which shows it on a four-character hardware display as controllers 50 to 53 on channel 10. The setup is in [The Live Environment](documents/LIVE_ENVIRONMENT.md#cues-where-the-piece-is-ha-cues).

___

## 16. Kinetics by hand

The kinetics need not come from a form. Any signal from 0 to 1 will do, and its bands can gate anything.

### 16.1 A signal for the arc

`lK` makes a `k` from two signals, one for the kinetics and one for the dynamics. Here a slow triangle plays the arc that the form of [§14](#14-form-and-kinetics) wrote out.

<!-- video 16.1: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="A signal for the arc" width="540"></a> -->

```haskell
 -- (tier is from 14.1)
do
  let
    f = id . swing8 0.62
    d = (* 1)
    arc = slow 64 $ lfo tri 0.1 1            -- a triangle: sixteen bars from the bottom and back
    -- arc = slow 32 $ lfo sine 0.1 1        -- a sine, eight bars round
    k = lK arc arc s (rep s 1)               -- a signal for the kinetics, a signal for the dynamics
  putStrLn "LAUNCH ¬¬"
  print s
  mapM_ id [launch, setbpm tempo
    ,display "" k
    ,tier f k $ d 0.9
    ]
```

The signal can be a fader or a pedal as easily as an LFO, and then the arc is something you play. Everything that reads `k` behaves as it does under a form.

### 16.2 Gates on anything

`ki` gates one pattern by a band of kinetics and `slate` gates a list of them together, so drums, or anything else, can come and go with the arc. The drums are on channel 10; [§19](#19-drums) has the kit.

<!-- video 16.2: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="Gates on anything" width="540"></a> -->

```haskell
 -- (tier and form are from 14.1; the kit is in Section 19)
drum f k d = p "drums" $ f $ stack [silence
  ,slate (0.2, 1) k [silence
    ,kick  "[1 0 1 0]/4"               -- kick on 1 and 3, from 0.2
    ]
  ,slate (0.5, 1) k [silence
    ,hhcl  "[0 1]"                     -- off-beat hats, from 0.5
    ]
  ,ki (0.8, 1) k $ snare "[0 1 0 1]/4" -- snare on 2 and 4, at the top only
  ] |* vel d

 -- LAUNCHER
do
  let
    f = id
    d = (* 1)
    arc = slow 64 $ lfo tri 0.1 1
    k = lK arc arc s (rep s 1)
    -- k = iK tempo form (rep s 1)             -- the same gates under the form of Section 14
    -- k = isolate (-4,2) $ lK arc arc s (rep s 1)   -- every line kept to its degrees from -4 to 2
  putStrLn "LAUNCH ¬¬"
  print s
  mapM_ id [launch, setbpm tempo
    ,display "" k
    ,tier f k $ d 0.9
    ,drum f k $ d 0.8
    ]
```

A band takes in its lower edge and leaves out its upper one, so `(0, 0.5)` and `(0.5, 1)` hand over cleanly, and a band that reaches 1 includes it. `kinPick k [a, b, c]` plays one pattern of a list, by where the kinetics stand, and its windows hand over the same way: at 0.5, `[a, b]` plays `b`. `isolate (-4,2)` on a `k` keeps only those degrees of every line that reads it.

___

## 17. Transport

`runSync` starts a clock that a piece and any hardware can follow: bar 0 counts in, and bar 1 is the start.

### 17.1 runSync and stopSync

<!-- video 17.1: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="runSync and stopSync" width="540"></a> -->

```haskell
 -- (tier and form are from 14.1)
do
  let
    f = id . swing8 0.62
    d = (* 1)
    k = iK tempo form (rep s 1)
  putStrLn "LAUNCH ¬¬"
  print s
  runSync tempo            -- from the top: a bar of count-in, then bar 1
  -- runSyncFrom 9 tempo   -- from bar 9
  -- runWith tempo         -- leave the clock running and change what plays, in place
  mapM_ id [launch, setbpm tempo
    ,display "" k
    ,preroll 4 $ d 0.5     -- clicks in the count-in
    -- ,metronome 4 $ d 0.3
    ,tier f k $ d 0.9
    ]
```

Run the launcher again with `runWith` in the place of `runSync` and what plays is changed without the clock moving. MIDI clock runs from the count-in and Start lands on bar 1, so a drum machine or a looper locks before the music begins. `stopSync` ends the clock; `hush` alone leaves it running. [§27](#27-score-mode) rehearses a passage with the same clock.


___

## 18. Sub and kick

A kick drum and a sub bass in one line, the sub on the bass note of whichever chord is sounding.

### 18.1 A sub that follows the root

`subKick` takes four things: the longest a sub note may be held, a rhythm for the sub's notes, a rhythm that cuts them off, and a rhythm for the kick. Each rhythm is a bar long.

<!-- video 18.1: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="A sub that follows the root" width="540"></a> -->

```haskell
subk f k d = p "subKick"
  $ f
    $ subKick d k root ( 1/4      -- the longest a sub note is held: a beat
    -- $ subKick d k fund ( 1/4   -- fund: the chord's root, where root is its bass
      ,"[1(3,8) . ~]"             -- sub on: three in eight, then a rest
      ,"[0 1 0 0]"                -- sub off: cut on the second beat
      ,"1*4"                      -- kick: four on the floor
    )

s <- lead "C maj" >>=
  \start
  -> seek "*"
  $ cue start
  $ tonal (hcKey "0#" $ hContext)
  $ len 4
  $ entropy 0.4
  $ gen

 -- LAUNCHER
do
  let
    f = id
    d = (* 1)
    k = iK tempo [at 0 1 1 s] (rep s 1)
  putStrLn "LAUNCH ¬¬"
  print s
  mapM_ id [launch, setbpm tempo
    ,display "" k
    ,grnd f k $ d 0.9
    ,subk f k $ d 0.8
    ]
```

Both go out on channel 10: the sub as notes 12 to 23 and the kick as note 24, which suits a sampler with a sub across one octave and a kick above it. Swap `root` for `fund` and the sub takes the chord's root where `root` takes its bass note; the two differ in an inversion.

### 18.2 A sub that grows with the form

`subKick'` takes a list in each place and spreads it over the kinetics, so the sub is long and sparse when little is playing and short and busy at the top. A length of 1 is no limit of the note's own: it is held until the next note or until the cut-off rhythm stops it, for two bars at most.

<!-- video 18.2: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="A sub that grows with the form" width="540"></a> -->

```haskell
subk f k d = p "subKick"
  $ f
    $ subKick' d k root
      ( [ 1, 1/2, 1/4 ]                                -- held: until it is cut off, two beats, a beat
      , [ "[1]/2", "[1(3,8)]/2", "[1(3,8,<0 2>)]" ]    -- sub on: sparse to busy
      , [ "[~]", "[~ ~ ~ 1]/2" ]                       -- sub off
      , [ "1*4", "[1*4, 1(3,8,<0 2>)]" ]               -- kick
      )

form = --    ki    dyn
  [ rh   1   0.2   0.5   s
  , rh   9   1.0   1.0   s
  , rh  17   0.2   0.5   s
  ]

 -- LAUNCHER
do
  let
    f = id
    d = (* 1)
    k = iK tempo form (rep s 1)
  putStrLn "LAUNCH ¬¬"
  print s
  mapM_ id [launch, setbpm tempo
    ,display "" k
    ,grnd f k $ d 0.9
    ,subk f k $ d 0.8
    ]
```

Each list is spread on its own, so three lengths and two kicks change at different moments, and a list of one is "always". The sub keeps its own level under the form's dynamic. It has its own gates too: the sub sounds from kinetics 0.1 and the kick from 0.2. Put it under the signal of [§16](#16-kinetics-by-hand) and ride the arc by hand.

___

## 19. Drums

Each drum has a name that takes a rhythm: `kick`, `snare`, `hhcl`. The folder [`live/drumpats`](live/drumpats) holds two hundred grooves written that way, by genre.

### 19.1 A kit and a groove

<!-- video 19.1: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="A kit and a groove" width="540"></a> -->

```haskell
(kickseq, snareseq, hhseq) =
  ( "[[1 0 0 0] [0 0 0 0] [1 0 0 0] [0 0 0 0]]/4"   -- kick on 1 and 3
  , "[[0 0 0 0] [0 0 0 0] [1 0 0 0] [0 0 0 0]]/4"   -- snare on 3
  , "[[1 0 1 0] [1 0 1 0] [1 0 1 0] [1 0 1 0]]/4"   -- hats in eighths
  ) :: (Pattern Bool, Pattern Bool, Pattern Bool)

drum f k d = p "drums" $ f $ stack [silence
  ,kick  kickseq  |* vel 1.0
  ,snare snareseq |* vel 0.9 |+ humanise 0.08
  ,hhcl  hhseq    |* vel (lfo tri 0.4 0.7)          -- the hats breathe
  -- ,ride  "[1 [1 1] 1 [1 1]]/4" |* vel 0.4        -- a ride, spang-a-lang
  ] |* vel d

 -- LAUNCHER
do
  let
    f = id . swing16 0.54
    d = (* 1)
    k = iK tempo [at 0 1 1 s] (rep s 1)
  putStrLn "LAUNCH ¬¬"
  print s
  mapM_ id [launch, setbpm tempo
    ,display "" k
    ,grnd f k $ d 0.9
    ,drum f k $ d 0.8
    ]
```

This is "rockers" from `live/drumpats/dub`. Open any file there, run its blocks, and add `,kgrv f k $ d 0.8` to a launcher; each file's `kgrv` ends `# ch 9`, the author's drum machine, so make it `# ch 10` for the kit used here. The files' combined hat, `hh`, reads `1` for closed and `2` for open where the other drums read a rhythm. The names send the notes of the author's kit on channel 10 (kick 0, closed hat 2, snare 7, and so on up the keyboard); for another kit write the note itself, `struct kickseq $ midinote 36 # ch 10`.

A file in an odd meter (marked `[eighth = pulse]`) counts the eighth as one cycle, so its bar of 7/8 lasts seven cycles where a launcher's bar lasts four. Set `tempo` to the eighth's pulse for one, and expect the groove to turn against the harmony and the bar counter.

___

## 20. A walking bass

`lineHarmony` writes a bass line through the changes: chord tones on the strong beats, steps and approach notes between them.

### 20.1 Four to the bar

The notes are chosen for you, bar by bar, from the chord, its scale and where the next chord is. The numbers say which beats of that line sound, so `"[1 ~ 3 ~]/4"` is the same line thinned to two in a bar. Unlike `arrange`, the list is spread over the kinetics: the first pattern plays at the bottom, the last at the top, and only one at a time.

<!-- video 20.1: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="Four to the bar" width="540"></a> -->

```haskell
walk f k d = p "lineHarmony"
  $ f
    $ lineHarmony d k root ["~"    -- the list is spread over the kinetics: nothing at the bottom
      ,"[1 ~ 3 ~]/4"               -- beats 1 and 3 of the line in the middle
      ,"[1 2 3 4]/4"               -- all four beats at the top
      -- ,"[1 2 3 [4 4]]/4"        -- and above that, a skip into the next bar
    ]# ch pianoChannel # legato 0.95

keys f k d = p "piano" $ f
  $ arrange (0,1) k (-9,9) T flow (overlapF 0) ["~"
    ,"[0,1,2]/4"                   -- the chord, held
  ]# ch pianoChannel |* vel 0.5 |+ oct 1 # legato 0.99 |* vel d

s <- lead "C maj" >>=
  \start
  -> seek "*"
  $ cue start
  $ tonal (hcKey "0#" $ hContext)
  $ len 8
  $ entropy 0.4
  $ gen

 -- LAUNCHER
do
  let
    f = id . swing8 0.62
    d = (* 1)
    k = iK tempo [at 0 1 1 s] (rep s 1)             -- kinetics at 1: four to the bar
    -- k = iK tempo [at 0 0.5 1 s] (rep s 1)        -- at a half: two to the bar
  putStrLn "LAUNCH ¬¬"
  print s
  mapM_ id [launch, setbpm tempo
    ,display "" k
    ,keys f k $ d 0.9
    ,walk f k $ d 0.9
    ]
```

Under a form ([§14](#14-form-and-kinetics)) the bass thickens as the piece does. It reads whatever the harmony is, the scales of [§24](#24-three-layers) and the jazz chords of [§26](#26-jazz-changes) included, and its channel is yours to change for a bass sound of its own.

___

## 21. Natural harmonics

The harmony played as the natural harmonics of an instrument's open strings: A, E, G, and a top string that is B or C.

### 21.1 The strings' own notes

`composite` reads numbers as "the lowest harmonic this chord allows, the next, the next", across all the strings. `harmonics` does the same for one string and rests where that string has nothing to offer. `overtoneMap` prints which string and which harmonic each number is.

<!-- video 21.1: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="The strings' own notes" width="540"></a> -->

```haskell
hmnx f k d = p "hmnx" $ do
  let o = ch pianoChannel
  f
    $ stack [silence
       -- --
      ,composite (0,1) k T ["~"       -- every string at once
      -- ,harmonics E (0,1) k T ["~"  -- the E string alone: what it cannot sound is a rest
        ,"[0,1,2]/4"                  -- the three lowest harmonics the chord allows
        -- ,"[-1,-2,-3]/4"            -- the three highest
        -- ,"[0 1 2 3 4 5 6 7]/2"     -- up through them
      ]# o |* vel 0.8
       -- --
    ]# legato 1 |* vel d

s <- lead "A min" >>=
  \start
  -> seek "*"
  $ cue start
  $ tonal (hcOvertones "A E G C" $ hContext)     -- only what those strings can sound
  $ len 4
  $ entropy 0.4
  $ gen

overtoneMap s T ["[0,1,2]/4"]                    -- which string and which harmonic each number is, bar by bar

 -- LAUNCHER
do
  let
    f = id
    d = (* 1)
    k = iK tempo [at 0 1 1 s] (rep s 1)
  putStrLn "LAUNCH ¬¬"
  print s
  mapM_ id [launch, setbpm tempo
    ,display "" k
    ,hmnx f k $ d 0.9
    ]
```

The numbers count up through whatever the bar allows, so one pattern fits every chord. Generating inside `hcOvertones` keeps every chord tone within reach of the strings. A `harmonics` line for each string, each on its own channel, spreads the progression across the instrument.

___

## 22. Voices

A progression is voices as well as chords: each degree of the voicing is a line that can be given to a player.

### 22.1 Four voices

`voiceLines` holds a pattern for each voice, and `vlGet` hands one to an `arrange` line. The lines are written once, at the top of the block, and read by name.

<!-- video 22.1: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="Four voices" width="540"></a> -->

```haskell
satb f k d = p "piano" $ do
  let o  = ch pianoChannel
      vl = voiceLines {_vl = "~"
        ,soprano = "[3]/4"               -- the top of the chord, a note a bar
        -- ,soprano = "[3 4 3 2]/4"      -- moving
        ,alto    = "[2]/4"
        ,tenor   = "[1]/4"
        ,bass    = "[0]/4"
        }
  f
    $ stack [silence
      ,arrange (0,1) k (-9,9) T flow (overlapF 0) ["~", vlGet Soprano vl] # o |+ oct 1 |* vel 0.8
      ,arrange (0,1) k (-9,9) T flow (overlapF 0) ["~", vlGet Alto    vl] # o          |* vel 0.6
      ,arrange (0,1) k (-9,9) T flow (overlapF 0) ["~", vlGet Tenor   vl] # o          |* vel 0.6
      ,arrange (0,1) k (-9,9) T root (overlapF 0) ["~", vlGet Bass    vl] # o |- oct 1 |* vel 0.8
    ]# legato 0.99 |* vel d

s <- lead "C maj" >>=
  \start
  -> seek "*"
  $ cue start
  $ tonal (hcKey "0#" $ hContext)
  $ len 8
  $ entropy 0.4
  $ gen

 -- LAUNCHER
do
  let
    f = id
    d = (* 1)
    k = iK tempo [at 0 1 1 s] (rep s 1)
  putStrLn "LAUNCH ¬¬"
  print s
  mapM_ id [launch, setbpm tempo
    ,display "" k
    ,satb f k $ d 0.9
    ]
```

A block of ten instruments shares one set of voice lines. The orchestra of [§28](#28-the-orchestra) takes the voice's name where `arrange` takes the pattern.

### 22.2 Divisi

A prime on a voice is a second line for the same players. The numbers count chord tones, so the second desk here is the same shape two chord tones higher.

<!-- video 22.2: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="Divisi" width="540"></a> -->

```haskell
 -- (s is from 22.1)
divs f k d = p "piano" $ do
  let o  = ch pianoChannel
      vl = voiceLines {_vl = "~"
        ,soprano  = "[3 2 1 0]/4"        -- first desk
        ,soprano' = "[5 4 3 2]/4"        -- second desk: the same shape, two chord tones up
        }
  f
    $ stack [silence
      ,arrange (0,1) k (-9,9) T flow (overlapF 0) ["~", vlGet Soprano  vl] # o |* divisi2
      ,arrange (0,1) k (-9,9) T flow (overlapF 0) ["~", vlGet Soprano' vl] # o |* divisi2
    ]# legato 0.99 |* vel d
```

Give the second desk a rhythm of its own. `soprano''` and `divisi3` make three desks; the `divisi` tags, multiplied on with `|*`, bring each part down so that together they weigh what one line did. [Algorithmic Orchestration](documents/ALGORITHMIC_ORCHESTRATION.md) has the rest.

___

## 23. Motifs

Write a motif as a rhythm and a contour, separately, and either one can be changed while the other is kept.

### 23.1 A rhythm and a contour

`>:<` puts the contour's notes on the rhythm's beats. The contour is degrees of the chord, so the motif keeps its shape and takes its notes from each bar.

<!-- video 23.1: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="A rhythm and a contour" width="540"></a> -->

```haskell
(rhythm, contour, motif) =
  ( son32                    -- the rhythm: a son clave
  -- ( "1(5,8)"              -- or any rhythm of your own
  , "[3 2 1 0]/4"            -- the contour: four degrees, falling
  , rhythm >:< contour       -- the contour's notes on the rhythm's beats
  ) :: (Pattern Bool, Pattern Int, Pattern Int)

motf f k d = p "piano" $ do
  let o = ch pianoChannel
  f
    $ stack [silence
       -- --
      ,arrange (0,1) k (-9,9) T flow (overlapF 0) ["~"
        ,motif                                            -- the motif
      ]# o |* vel 0.8 |+ oct 1
       -- --
      ,arrange (0,1) k (-9,9) T grid (overlapF 0) ["~"
        ,"[0]/4"                                          -- bass tone
      ]# o |* vel 0.6 |- oct 1
       -- --
    ]# legato 0.99 |* vel d
```

`rumba32`, `bossa32` and `bellpat32` are there beside `son32`, each with its `23` turned round, and any rhythm of your own will do.

### 23.2 Developing it

The same two parts, turned about: the contour backwards, upside down, late, or on the beats the rhythm left out.

<!-- video 23.2: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="Developing it" width="540"></a> -->

```haskell
 -- (rhythm, contour and motif are from 23.1)
motf f k d = p "piano" $ do
  let o = ch pianoChannel
  f
    $ stack [silence
       -- --
      ,arrange (0,1) k (-9,9) T flow (overlapF 0) ["~"
        ,motif                                            -- as it was
        -- ,rhythm >:< retro contour                      -- the contour backwards
        -- ,rhythm >:< mirror 3 contour                   -- upside down, turned about degree 3
        -- ,1 ~> motif                                    -- a beat late
        -- ,inv rhythm >:< contour                        -- on the beats the rhythm left out
      ]# o |* vel 0.8 |+ oct 1
       -- --
      ,arrange (0,1) k (-9,9) T grid (overlapF 0) ["~"
        ,"[0]/4"                                          -- bass tone
      ]# o |* vel 0.6 |- oct 1
       -- --
    ]# legato 0.99 |* vel d
```

Leave two of these lines in and the motif answers itself. Under a form ([§14](#14-form-and-kinetics)) put the plain motif in a low band and its developments in the higher ones.

___

## 24. Three layers

Every progression has three layers, bar for bar: `T` the chords, `S` a pentatonic scale for each, `M` a seven-note mode. The fourth word of an `arrange` line says which one a pattern reads.

### 24.1 Chord, pentatonic, mode

`genP` generates the scales first: it moves through eleven pentatonics, and the chords are found inside them. `genI` to `genXI` are `genP` begun on each of the eleven.

<!-- video 24.1: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="Chord, pentatonic, mode" width="540"></a> -->

```haskell
lyrs f k d = p "piano" $ do
  let o = ch pianoChannel
  f
    $ stack [silence
       -- --
      ,arrange (0,1) k (-9,9) S flow (overlapF 0) ["~"    -- S: the bar's pentatonic
      -- ,arrange (0,1) k (-9,9) T flow (overlapF 0) ["~" -- T: the chord
      -- ,arrange (0,1) k (-9,9) M flow (overlapF 0) ["~" -- M: the bar's mode
        ,"[0 1 2 3 4 3 2 1]/4"                            -- up five and back: a scale where there is one
      ]# o |* vel 0.8 |+ oct 1
       -- --
      ,arrange (0,1) k (-9,9) T grid (overlapF 0) ["~"
        ,"[0,1,2]/4"                                      -- the chord under it
      ]# o |* vel 0.5
       -- --
    ]# legato 0.99 |* vel d

s <- lead "E min" >>=
  \start
  -> seek "*"
  $ cue start
  $ len 8
  $ entropy 0.5
  $ genVI'       -- genP, begun on the sixth of its eleven pentatonics
```

The layers combine as well: `TS`, `TM` and `SM` are two at once, `TSM` all three, and `PT` only the notes all three share.

### 24.2 Steering the scales

The eleven pentatonics are grouped in families of three, twelve of them, each family holding eight notes in all. A context can hold the progression to one family, and a line of the chain can then say which of its three each bar takes; that line sets the length too.

<!-- video 24.2: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="Steering the scales" width="540"></a> -->

```haskell
s <- lead "E min" >>=
  \start
  -> seek "*"
  $ cue start
  $ tonal (hcTristrata "5" $ hContext)        -- keep to one family of three pentatonics: eight notes in all
  -- $ relStrata "1 1 2 2 3 3 1 1"            -- and say which of the three each bar takes (this sets the length)
  $ len 8
  $ entropy 0.5
  $ genVI'

genPReport s                             -- which pentatonic each bar took, and the family it belongs to
```

Play along on the five notes of the `S` layer while the harmony moves under them. `seek "*" $ absStrata "I V X I" $ genI` names the pentatonics themselves, a bar each. The framework is set out in [Octatripentatonics](documents/OCTATRIPENTATONICS.md).

### 24.3 The same layers on any progression

A progression from `gen` or `genJ` has the layers too. Its keys are worked out from the chords, and each bar is given the mode of its key and the pentatonic that suits it. One written by hand asks for them with `chordscale`.

<!-- video 24.3: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="The same layers on any progression" width="540"></a> -->

```haskell
s <- lead "C maj" >>=
  \start
  -> seek "*"
  $ cue start
  $ len 8
  $ entropy 0.5
  $ gen          -- an ordinary progression: its scales are worked out from its keys

-- s = chordscale (fromChords [[0,4,7], [9,0,4], [2,5,9], [7,11,2]])   -- one written by hand asks for them

chordscaleReport s                       -- key, mode and pentatonic for every bar
```

The walking bass of [§20](#20-a-walking-bass) reads the same keys. A third beat can fall on a note of the key when it suits better than a chord tone. The passing notes come from the chords around them and the semitones beside the note they lead to, and one that fills a minor third is favoured when it belongs to the key. [Chordscale](documents/CHORDSCALE.md) has how the keys are found.

___

## 25. Polytonal harmony

`genE` generates three progressions of triads at once, made so that the first with either of the others sounds a four-note chord, and all three together five.

### 25.1 Three progressions at once

`T` is a progression like any from `gen`. `S` and `M` are two more, each of them good harmony by itself, chosen bar by bar to share two notes with the chord under them.

<!-- video 25.1: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="Three progressions at once" width="540"></a> -->

```haskell
poly f k d = p "piano" $ do
  let o = ch pianoChannel
  f
    $ stack [silence
       -- --
      ,arrange (0,1) k (-9,9) TS flow (overlapF 0) ["~"       -- two of them together: four notes
      -- ,arrange (0,1) k (-9,9) S flow (overlapF 0) ["~"     -- the second progression alone
      -- ,arrange (0,1) k (-9,9) M flow (overlapF 0) ["~"     -- the third
      -- ,arrange (0,1) k (-9,9) TSM flow (overlapF 0) ["~"   -- all three: five notes
        ,"[0 1 2 3]/4"
      ]# o |* vel 0.7 |+ oct 1
       -- --
      ,arrange (0,1) k (-9,9) T root (overlapF 0) ["~"        -- the first progression's bass
        ,"[0]/4"
      ]# o |* vel 0.7 |- oct 1
       -- --
    ]# legato 0.99 |* vel d

s <- lead "C maj" >>=
  \start
  -> seek "*"
  $ cue start
  $ len 8
  $ entropy 0.3
  $ genE'        -- a table for each bar: the three triads and what they make together
```

Give `T`, `S` and `M` to three instruments ([§28](#28-the-orchestra)) for three progressions that lock into one. `genEReport s` prints every layer as its own grid.

### 25.2 The best of several, and a few bars again

`attempt` ranks all three progressions, and how far apart they move. `genFrom` regenerates all three together. A key, a set of roots or a tuning in the context holds all three; direction, drift, a pedal and the spacing of inversions shape the first alone, since it owns the bass.

<!-- video 25.2: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="The best of several, and a few bars again" width="540"></a> -->

```haskell
 -- (poly is from 25.1)
s <- lead "C maj" >>=
  \start
  -> seek "*"
  $ attempt 3 12           -- ranked on all three progressions, and on how far apart they move
  $ cue start
  $ tonal (hcKey "0#" $ hContext)   -- a key holds all three progressions
  $ len 8
  $ entropy 0.4
  $ genE''

s <- seek "*" $ entropy 0.3 $ genFrom s 3 5       -- bars 3 to 5 again, all three progressions together

genEReport s
```

Walk a bass ([§20](#20-a-walking-bass)) under the first progression while a line reads `PT`, the notes the three share. [Polytonal](documents/POLYTONAL.md) has the two ways the triads can sit.

___

## 26. Jazz changes

`genJ` generates leadsheet changes, learned from 2,614 jazz tunes: sevenths, altered dominants, slash chords.

### 26.1 Changes from a leadsheet symbol

`leadJ` reads a chord symbol as a leadsheet writes it. The chords come out with as many notes as the tunes gave them, from three to six.

<!-- video 26.1: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="Changes from a leadsheet symbol" width="540"></a> -->

```haskell
comp f k d = p "piano" $ do
  let o = ch pianoChannel
  f
    $ stack [silence
       -- --
      ,arrange (0,1) k (-9,9) T flow (overlapF 0) ["~"
        ,"[~ [0,1,2,3] ~ [~ [0,1,2,3]]]/4"                -- comping: on two, and pushed into the next bar
      ]# o |* vel 0.7 |+ oct 1 # legato 0.5
       -- --
    ] |* vel d

s <- leadJ "Cm7" >>=          -- a leadsheet symbol
-- s <- leadJ "Dm7/G" >>=     -- a slash chord: the G is kept in the bass
  \start
  -> seek "*"
  $ cue start
  $ len 8
  $ entropy 0.3
  $ genJ'

 -- LAUNCHER
do
  let
    f = id . swing8 0.62
    d = (* 1)
    k = iK tempo [at 0 1 1 s] (rep s 1)
  putStrLn "LAUNCH ¬¬"
  print s
  mapM_ id [launch, setbpm tempo
    ,display "" k
    ,comp f k $ d 0.9
    ]
```

`tonal`, `attempt` and `genFrom` all work as before: add `$ tonal (hcKey "0#" $ hContext)` for changes in C.

### 26.2 Whose changes

Jazz names blend as the classical ones do, and part of a name is enough. A classical name does something else: at every step that composer's harmony is asked what it would do next, and the jazz changes that agree are favoured. `steer` says how strongly.

<!-- video 26.2: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="Whose changes" width="540"></a> -->

```haskell
 -- (comp is from 26.1)
s <- leadJ "Cm7" >>=
  \start
  -> seek "theloniousmonk:60 johncoltrane:40"   -- a blend of jazz composers
  -- -> seek "monk"                              -- part of a name is enough
  -- -> seek "debussy"                           -- a classical composer steers the jazz changes
  -- $ steer 8                                   -- how hard: switch this in with a classical name
  $ cue start
  $ len 8
  $ entropy 0.4
  $ genJ'
```

`"monk debussy"` does both at once. Jazz generation has no fallback, so `seek "none"` is refused here. [`live/docs/JAZZ_DIAGNOSTIC.tidal`](live/docs/JAZZ_DIAGNOSTIC.tidal) looks inside the jazz graph step by step.

### 26.3 Walking the changes

The walking bass of [§20](#20-a-walking-bass) reads jazz chords as they are, sevenths and alterations included.

<!-- video 26.3: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="Walking the changes" width="540"></a> -->

```haskell
 -- (comp and s are from 26.1 or 26.2: s has to be a progression from genJ)
walk f k d = p "lineHarmony"
  $ f
    $ lineHarmony d k root ["~"
      ,"[1 2 3 4]/4"               -- four to the bar
    ]# ch pianoChannel # legato 0.95

chordscaleReport s             -- the scale the bass reads in each bar

 -- LAUNCHER
do
  let
    f = id . swing8 0.62
    d = (* 1)
    k = iK tempo [at 0 1 1 s] (rep s 1)
  putStrLn "LAUNCH ¬¬"
  print s
  mapM_ id [launch, setbpm tempo
    ,display "" k
    ,comp f k $ d 0.7
    ,walk f k $ d 0.9
    -- ,drum f k $ d 0.6       -- the kit of Section 19, with the ride switched in
    ]
```

Mute the piano and listen to the bass alone. On a thirteenth chord it finds the fifth the voicing leaves out, and it steps round the altered notes.


___

## 27. Score mode

Music written out note for note, on numbered bars, in the same blocks and under the same launcher as everything before.

### 27.1 A key and a line

A key is a progression of one bar, so it goes where a progression goes. A line is written as degrees of that key: here 0 is D, 1 is E, and so on up, with negative numbers below. `bars 1 4` places a block on the bars of the score, and `score` plays the blocks in order. A score plays once, from bar 1, so `runSync` starts it: bar 0 is the count-in.

<!-- video 27.1: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="A key and a line" width="540"></a> -->

```haskell
key = inKey D "major"       -- a key is a progression of one bar

 -- Beethoven, the Ode to Joy: the numbers are degrees of the key, 0 is D
ode f k d = p "piano" $ f $ score
   -- The tune, over a bass on the first of each bar.
  [bars 1 4 $ stack [silence
     ,note (degrees M 1 k "[[2 2 3 4] [4 3 2 1] [0 0 1 2] [2@3 1 1@4]]/16") # vel (dyn "mf")
     ,note (degrees M 0 k "[0 -3 0 -3]/16")                                 # vel (dyn "p")
     ]
   -- The answer, closing on D.
  ,bars 5 8 $ stack [silence
     ,note (degrees M 1 k "[[2 2 3 4] [4 3 2 1] [0 0 1 2] [1@3 0 0@4]]/16") # vel (dyn "mf")
     ,note (degrees M 0 k "[0 -3 0 [-3 0]]/16")                             # vel (dyn "p")
     ]
  ] # ch pianoChannel |* vel d

 -- LAUNCHER
do
  let
    f = id
    d = (* 1)
    k = iK tempo [rh 1 1 1 key] (rep key 1)
  putStrLn "LAUNCH ¬¬"
  print key
  runSync tempo                  -- a score plays once, from bar 1, so the clock starts it
  mapM_ id [launch, setbpm tempo
    ,display "" k
    ,preroll 4 $ d 0.5           -- the count-in, in bar 0
    ,ode f k $ d 0.9
    ]
```

A number after `@` is a length, so `[2@3 1 1@4]` is a dotted quarter, an eighth and a half. The `"mf"` can be a pattern of marks, and `vel (dyn "p" * (slow 16 $ ramp 1 1.3))` swells over four bars.

### 27.2 Key signatures as states

Several keys fused together are the states of one piece, and the selection in `k` says which is in force. The tune is not rewritten: its numbers are read in whichever key that is.

<!-- video 27.2: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="Key signatures as states" width="540"></a> -->

```haskell
 -- (ode is from 27.1)
key = fuse [inKey D "major", inKey D "minor", inKey G "major"]      -- three key signatures

 -- LAUNCHER
do
  let
    f = id
    d = (* 1)
    k = iK tempo [rh 1 1 1 key] (warp "1")              -- the first: D major
    -- k = iK tempo [rh 1 1 1 key] (warp "2")           -- the same numbers in D minor
    -- k = iK tempo [rh 1 1 1 key] (warp "[1 2]/8")     -- major for the first phrase, minor for the answer
    -- k = iK tempo [rh 1 1 1 key] (warp "3")           -- from a new tonic: the tune in G
  putStrLn "LAUNCH ¬¬"
  print key
  runSync tempo
  mapM_ id [launch, setbpm tempo
    ,display "" k
    ,preroll 4 $ d 0.5
    ,ode f k $ d 0.9
    ]
```

Two signatures on one tonic number their notes alike, so a change of mode acts as an accidental, and a new tonic is a modulation. [`live/examples/04-SCORE.tidal`](live/examples/04-SCORE.tidal) writes the G sharps of Bach's Air that way.

### 27.3 Ornaments

`orn` takes a row of signs written over the row of notes they decorate, `~` where a note has none.

<!-- video 27.3: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="Ornaments" width="540"></a> -->

```haskell
key = inKey D "major"

ode f k d = p "piano" $ f $ score
  [bars 1 4 $ stack [silence
     ,note (degrees M 1 k $ orn "[[~ mor ~ ~] [turn ~ ~ ~] [~ ~ ~ ~] [tr@3 ~ ~@4]]/16"         -- the signs, over their notes
                                "[[2 2 3 4] [4 3 2 1] [0 0 1 2] [2@3 1 1@4]]/16") # vel (dyn "mf")
     ,note (degrees M 0 k "[0 -3 0 -3]/16")                                 # vel (dyn "p")
     ]
  ,bars 5 8 $ stack [silence
     ,note (degrees M 1 k $ orn "[[~ ~ app ~] [~ ~ ~ ~] [sl ~ ~ ~] [tr@3 ~ ~@4]]/16"
                                "[[2 2 3 4] [4 3 2 1] [0 0 1 2] [1@3 0 0@4]]/16") # vel (dyn "mf")
     ,note (degrees M 0 k "[0 -3 0 [-3 0]]/16")                             # vel (dyn "p")
     ]
  ] # ch pianoChannel |* vel d
```

| sign | |
|---|---|
| `tr` `trt` `trm` | a trill from the upper note; the same with a turned ending; a trill from the main note |
| `mor` `turn` | a mordent; a turn |
| `app` `pdv` `acc` | an appoggiatura from above; from below; a crushed note |
| `sl` `sld` | a slide up into the note; down into it |
| `arp` `arpd` | a chord rolled from the bottom; from the top |

A word that is none of these leaves its note plain.

Swap one sign for another and hear the difference, then run it under the D minor of 27.2: the trill takes its upper note from whichever key is in force.

### 27.4 Written lines over generated harmony

Put a generated progression where the key was and the same written line is read from each bar's own scale.

<!-- video 27.4: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="Written lines over generated harmony" width="540"></a> -->

```haskell
 -- (ode and key are from 27.3, grnd from 1.1)
s <- lead "D maj" >>=
  \start
  -> seek "*"
  $ cue start
  $ tonal (invSkip 1 $ hcKey "2#" $ hContext)
  $ len 8          -- a bar of harmony to each bar of the tune
  $ entropy 0.3
  $ gen

 -- LAUNCHER
do
  let
    f = id
    d = (* 1)
    k = iK tempo [rh 1 1 1 s] (rep s 1)                 -- the generated eight in the place of the key
    -- k = iK tempo [rh 1 1 1 key] (rep key 1)          -- Beethoven's
  putStrLn "LAUNCH ¬¬"
  print s
  runSync tempo
  mapM_ id [launch, setbpm tempo
    ,display "" k
    ,preroll 4 $ d 0.5
    ,ode f k $ d 0.9
    ,grnd f k $ d 0.5            -- the piano of 1.1, playing the chords the tune is now read from
    ]
```

The tune keeps its shape and bends with the harmony. Generate again for another harmonisation, then raise the entropy and hear how far the tune will bend.

### 27.5 Rehearsing

The `runSync` family starts a score anywhere: from a bar, between two bars once, or round a passage on a loop. Each keeps the count-in.

<!-- video 27.5: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="Rehearsing" width="540"></a> -->

```haskell
 -- (ode and key are from 27.3)
do
  let
    f = id
    d = (* 1)
    k = iK tempo [rh 1 1 1 key] (rep key 1)
  putStrLn "LAUNCH ¬¬"
  print key
  runSync tempo                          -- from the top
  -- runSyncFrom 5 tempo                 -- from bar 5
  -- runSyncBetween 5 8 tempo            -- bars 5 to 8, once
  -- runSyncLoop 5 8 tempo               -- bars 5 to 8, on a loop
  -- runWith tempo                       -- the clock left alone: what plays is changed in place
  mapM_ id [launch, setbpm tempo
    ,display "" k
    ,preroll 4 $ d 0.5
    ,ode f k $ d 0.9
    ]
```

To work on a passage, loop it, change a note in its block, run the block, and run the launcher with `runWith` switched in: the music changes and the clock does not move.

### 27.6 Repeats and tempo changes

`assemble` plays the printed bars in another order, written as a score writes it, with repeat signs. `tempi` writes the tempo bar by bar, in the place of `setbpm`.

<!-- video 27.6: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="Repeats and tempo changes" width="540"></a> -->

```haskell
order = "|: 1-4 :| 5-8"          -- the bars as played: the first phrase twice
-- order = ""                    -- as written

ode f k d = p "piano" $ f $ assemble order $ score
  [bars 1 4 $ stack [silence
     ,note (degrees M 1 k "[[2 2 3 4] [4 3 2 1] [0 0 1 2] [2@3 1 1@4]]/16") # vel (dyn "mf")
     ,note (degrees M 0 k "[0 -3 0 -3]/16")                                 # vel (dyn "p")
     ]
  ,bars 5 8 $ stack [silence
     ,note (degrees M 1 k "[[2 2 3 4] [4 3 2 1] [0 0 1 2] [1@3 0 0@4]]/16") # vel (dyn "mf")
     ,note (degrees M 0 k "[0 -3 0 [-3 0]]/16")                             # vel (dyn "p")
     ]
  ] # ch pianoChannel |* vel d

 -- LAUNCHER
do
  let
    f = id
    d = (* 1)
    k = iK tempo [rh 1 1 1 key] (rep key 1)
  putStrLn "LAUNCH ¬¬"
  print key
  runSync tempo
  mapM_ id [launch, setbpm tempo
    -- ,tempi [bars 0 0 $ bpm (tempo / 2), bars 1 8 $ bpm tempo, bars 9 12 $ bpm (tempo * 0.8)]   -- the answer slower
    ,display order k                     -- the panel counts the bars as played and shows the bar as written
    ,preroll 4 $ d 0.5
    ,ode f k $ d 0.9
    ]
```

`[1. 4]` and `[2. 8]` in an order are first and second endings. With an order in force the rehearsal bars of 27.5 count as played: `runSyncLoop 9 12 tempo` loops the answer.

___

## 28. The orchestra

The orchestral instruments each know their own range and channel. The channels are the rig's, declared in the boot file: on the default one, flute 1, oboe 2, clarinet 3, bassoon 4, horn 5, trombone 6, harp and harpsichord 7, timpani 8, percussion 9 and 11, and the strings on 16, with pizzicato 12, spiccato 13, marcato 14 and legato 15. [Algorithmic Orchestration](documents/ALGORITHMIC_ORCHESTRATION.md) is the full account.

### 28.1 Instruments and voice lines

An instrument line reads like an `arrange` line with the voice's name at the end: a layer, a band of kinetics, `k`, the voice lines, a voicing, and which voice it plays.

<!-- video 28.1: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="Instruments and voice lines" width="540"></a> -->

```haskell
orchestra f k d = p "orch" $ do
  let vl = voiceLines {_vl = "~"
        ,soprano = "[3 4 3 2]/4"                   -- the top line moves
        ,alto    = "[1]/4"
        ,tenor   = "[2]/4"
        ,bass    = "[0 ~ 0 ~]/4"
        }
  f
    $ stack [silence
      ,flute      T (0,1) k vl flow Soprano        -- the flute has the soprano's line
      -- ,oboe    T (0,1) k vl flow Soprano        -- doubled by the oboe
      ,clarinet   T (0,1) k vl flow Alto
      ,horn       T (0,1) k vl flow Tenor
      ,cello      T (0,1) k vl grid Bass
      ,contrabass T (0,1) k vl grid Bass8vb        -- the same line an octave down
    ] |* vel d

s <- lead "C maj" >>=
  \start
  -> seek "*"
  $ cue start
  $ tonal (invSkip 1 $ hcKey "0#" $ hContext)
  $ len 8
  $ entropy 0.3
  $ gen

 -- LAUNCHER
do
  let
    f = id
    d = (* 1)
    k = iK tempo [at 0 1 1 s] (rep s 1)
  putStrLn "LAUNCH ¬¬"
  print s
  mapM_ id [launch, setbpm tempo
    ,display "" k
    ,orchestra f k $ d 0.9
    ]
```

A note outside an instrument's range is left out. `Soprano8va`, `Bass8vb` and the rest put a voice up or down an octave. Under a form the `(0,1)` of each line is its band: bring the horn in at `(0.5,1)` and the flute at `(0.7,1)`.

### 28.2 Articulations and percussion

A tag after a string line changes how it is played, and on the default rig the channel it plays on. Percussion takes a rhythm, as the drums of [§19](#19-drums) do, and the timpani a voice.

<!-- video 28.2: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="Articulations and percussion" width="540"></a> -->

```haskell
 -- (s is from 28.1)
strs f k d = p "strg" $ do
  let vl = voiceLines {_vl = "~"
        ,soprano = "[3 4 3 2]/4"
        ,alto    = "[1 ~ 1 ~]/4"
        ,bass    = "[0 ~ 0 ~]/4"
        }
  f
    $ stack [silence
      ,violin1    T (0,1) k vl flow Soprano # legg       -- a smooth bow
      -- ,violin1 T (0,1) k vl flow Soprano # marc       -- marked
      -- ,violin1 T (0,1) k vl flow Soprano # spicc      -- off the string
      ,viola      T (0,1) k vl flow Alto    # pizz       -- plucked
      ,cello      T (0,1) k vl grid Bass    # pizz
    ] |* vel d

perc f k d = p "perc" $ do
  let vl = voiceLines {_vl = "~"
        ,bass    = "[0 ~ ~ 0]/4"
        }
  f
    $ stack [silence
      ,timpani    T (0,1) k vl root Bass8vb              -- on the chord's bass note, in the drums' octave
      ,bassdrum   "[1 0 0 0]/4"                          -- a rhythm, as the drums of Section 19
      ,triangle   "[0 1 0 1]/4"
      -- ,snaredrum "[x ~ x a r@2 ~ k]/4"                -- x a stroke, a an accent, r a roll, k the rim
    ] |* vel d

 -- LAUNCHER
do
  let
    f = id
    d = (* 1)
    k = iK tempo [at 0 1 1 s] (rep s 1)
  putStrLn "LAUNCH ¬¬"
  print s
  mapM_ id [launch, setbpm tempo
    ,display "" k
    ,strs f k $ d 0.9
    ,perc f k $ d 0.7
    ]
```

The tags follow the form like anything else: `kinPick k [pizz, legg, marc]` plucks at the bottom of the arc and digs in at the top. `snaredrum` reads letters where the others read beats: `x` a stroke, `X` a loud one, `a` an accent, `r` a roll for the length of its step, `k` the rim.

### 28.3 A continuo

A continuo part plays itself from the chords: a bass line and the harmony above it, as a harpsichordist would realise a figured bass.

<!-- video 28.3: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="A continuo" width="540"></a> -->

```haskell
 -- (s is from 28.1, strs from 28.2)
ctuo f k d = p "ctuo" $ do
  let vl = voiceLines {_vl = "~"
        ,continuo = "2"              -- chords: 1 whole notes, 2 halves, 4 quarters, 8 eighths
        ,basso    = "4"              -- the bass line, counted the same way
        ,style    = "plain"          -- how the hands play: plain broken brise alberti sweep
        -- ,style = "broken"
        ,suspend  = 0                -- 1: a suspension wherever one fits
        ,graces   = 0                -- 1: an ornament wherever one fits
        }
  f
    $ stack [silence
      ,harpsichord T (0,1) k vl grid Continuo            -- both hands
      ,cello       T (0,1) k vl grid Basso               -- the bass line alone
    ] |* vel d

 -- LAUNCHER
do
  let
    f = id
    d = (* 1)
    k = iK tempo [at 0 1 1 s] (rep s 1)
  putStrLn "LAUNCH ¬¬"
  print s
  mapM_ id [launch, setbpm tempo
    ,display "" k
    ,ctuo f k $ d 0.9
    -- ,strs f k $ d 0.7             -- the strings of 28.2 over it
    ]
```

It goes under anything: a written tune ([§27](#27-score-mode)), a motif, a generated top line. The harpsichord shares channel 7 with the harp, and on the JV-1010 a launcher chooses between them with `,setContinuo harpsichordV`.

### 28.4 The orchestra in score form

The opening of Schubert's Great C major symphony: two horns alone, then the winds with the tune over plucked strings. Each instrument has a second form with a prime, for written notes: a layer, an octave, a dynamic, `k` and the line. The piece is written once, in bar order, and `section` hands each family its own lines as a launcher line.

<!-- video 28.4: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="The orchestra in score form" width="540"></a> -->

```haskell
tempo = 76
key = inKey C "major"

 -- Schubert, Symphony in C major D.944, the opening: degrees of the key, 0 is C
tune, under, ground :: Pattern Int
tune   = "[[0@2 1 2] [-2@3 -1 0@4] [3@3 1 2@4] [4@2 1 2] [-2@3 -1 0@4] [1@3 2 0@4] [1@3 2] 0]/32"         -- eight bars
under  = "[[2@2 3 4] [0@2 3@2 2@3 1] [3@3 1 2@4] [4@2 1 2] [0@2 3@2 2@3 0] [3 4 2@2] [1@3 2] 0]/32"       -- the first bassoon
ground = "[[0 ~ ~ 0] [3 1 -2 ~] [1 4 0 ~] [2 3 4 [~ 2]] [3 1 -2 ~] [-1 -3 0 5] [3 ~ 4 ~] [0 ~ ~ 2]]/32"   -- the plucked bass

great k = score
   -- The two horns alone.
  [bars 1 8 $ horn' M 1 "p" k tune
   -- The winds have it, the strings plucked under them.
  ,bars 9 16 $ stack [silence
     ,oboe'       M 2    "p" k tune          -- an instrument, a layer, an octave, a dynamic, k, its notes
     ,clarinet'   M 2    "p" k tune
     ,bassoon'    M 1    "p" k under
     ,cello'      M 0    "p" k ground # pizz
     ,contrabass' M (-1) "p" k ground # pizz
     ]
  ]

wind = section great "wind"      -- each family's lines of the score, as a launcher line
brss = section great "brss"
strg = section great "strg"

 -- LAUNCHER
do
  let
    f = id
    d = (* 1)
    k = iK tempo [rh 1 1 1 key] (rep key 1)
  putStrLn "LAUNCH ¬¬"
  print key
  runSync tempo
  -- runSyncLoop 9 16 tempo
  mapM_ id [launch, setbpm tempo
    ,display "" k
    ,follow
    ,preroll 4 $ d 0.5
    ,wind f k $ d 0.9
    ,brss f k $ d 0.9
    ,strg f k $ d 0.9
    ]
```

Balance the families on their launcher lines, or put one in a comment and launch again. While it plays, `mute "wind"` takes the winds out and `unmute "wind"` brings them back. `[wind, brss, strg] = section great <$> ["wind", "brss", "strg"]` binds the three at once.

### 28.5 From score to kinetics

The same lines, taken out of their bars and put into bands of kinetics: horns at the bottom, winds and the plucked bass in the middle, trombones and bowed strings at the top. A form then says when each plays, and a generated progression can take the place of the key.

<!-- video 28.5: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="From score to kinetics" width="540"></a> -->

```haskell
 -- (tune, under, ground and key are from 28.4; these three take the place of its sections)
brss f k d = p "brss" $ f $ stack [silence
  ,slate (0, 0.35) k [silence
    ,horn'       M 1    "p"  k tune                -- the horns alone, at the bottom
    ]
  ,slate (0.7, 1) k [silence
    ,trombone'   M 1    "ff" k tune                -- the trombones, at the top
    ,basstrom'   M 0    "ff" k tune
    ]
  ] |* vel d

wind f k d = p "wind" $ f $ stack [silence
  ,slate (0.35, 1) k [silence
    ,oboe'       M 2    "p"  k tune                -- the winds, from the middle up
    ,clarinet'   M 2    "p"  k tune
    ,bassoon'    M 1    "p"  k under
    ]
  ] |* vel d

strg f k d = p "strg" $ f $ stack [silence
  ,slate (0.35, 0.7) k [silence
    ,cello'      M 0    "p"  k ground # pizz       -- plucked under the winds
    ,contrabass' M (-1) "p"  k ground # pizz
    ]
  ,slate (0.7, 1) k [silence
    ,violin1'    M 1    "ff" k tune                -- bowed, with the trombones
    ,viola'      M 1    "ff" k tune # legg
    ,cello'      M 0    "ff" k tune # legg
    ]
  ] |* vel d

s <- lead "C maj" >>=
  \start
  -> seek "*"
  $ cue start
  $ tonal (invSkip 1 $ hcKey "0#" $ hContext)
  $ len 8          -- a bar of harmony to each bar of the tune
  $ entropy 0.3
  $ gen

form h = --   ki    dyn
  [ rh'  1   0.2   0.6   h   -- the horns
  , rh'  9   0.5   0.7   h   -- the winds over the plucked bass
  , rh' 17   0.9   1.0   h   -- the winds, with the trombones and the bowed strings
  , rh  25   0.2   0.6   h   -- and round again
  ]

 -- LAUNCHER
do
  let
    f = id
    d = (* 1)
    k = iK tempo (form key) (rep key 1)       -- Schubert's harmony: the one key
    -- k = iK tempo (form s) (rep s 1)        -- the generated eight: the tune bends with each bar
  putStrLn "LAUNCH ¬¬"
  print s
  runSync tempo
  mapM_ id [launch, setbpm tempo
    ,display "" k
    ,preroll 4 $ d 0.5
    ,wind f k $ d 0.9
    ,brss f k $ d 0.9
    ,strg f k $ d 0.9
    ]
```

These are the lines of 28.4, note for note. Give the horns sixteen bars by moving the form's nodes, or swap the form for the signal of [§16](#16-kinetics-by-hand) and bring the orchestra in by hand. [`live/examples/05-ALGORITHMIC_ORCHESTRATION.tidal`](live/examples/05-ALGORITHMIC_ORCHESTRATION.tidal) is this example as a file of its own.

___

## 29. Snippets

The editor's snippet library, [`live/system/pulsar/snippets.cson`](live/system/pulsar/snippets.cson), types the shapes of this guide for you: a prefix, Tab, and the stops to fill in. It is for Pulsar with the TidalCycles package.

**The prefix index:**

| Group | Prefixes |
|---|---|
| Session | `state` |
| Generation | `ctx` · `gen` · `formless` · `dance` |
| Launchers | `launch` · `p` · `rr` · `slate` · `cc` · `mark` · `harm` · `minimal` · `deeptech` |
| Groove | `subk` · `walk` |
| Motifs | `motif` |
| Orchestra | `orchsec` · `tutti` · `instr` · `ctuo` |
| Score | `score` · `line` |
| Hardware* | `k909` · `kmpc` · `m32` · `mdf` · `rc10` · `dkit` |
| Studio rig* | `grnd` · `mini` · `jura` · `hmnx` · `omap` · `slce` · `kgrv` · `s101` · `smpl` · `auto` · `gnlr` |

(\* the author's rig: [The Live Environment](documents/LIVE_ENVIRONMENT.md).)

### 29.1 A piece from four prefixes

On an empty line type `ctx` and press Tab, then `gen`, `formless` and `launch`, filling in the stops as they come: a key, a starting chord, a composer, a length, the entropy. `formless` makes the one-node form that the launcher reads.

<!-- video 29.1: <a href="https://youtu.be/ID"><img src="https://img.youtube.com/vi/ID/maxresdefault.jpg" alt="A piece from four prefixes" width="540"></a> -->

Then try `state` on a new file: the three in one, with a transport and a form.

___

## 30. Going further

| | |
|---|---|
| [Composer Catalogue](documents/COMPOSERS.md) | the corpora and every composer's name |
| [Chordscale](documents/CHORDSCALE.md) | key areas and the scale layers |
| [Octatripentatonics](documents/OCTATRIPENTATONICS.md) | the eleven pentatonics and their families |
| [Polytonal](documents/POLYTONAL.md) | three progressions at once |
| [Algorithmic Orchestration](documents/ALGORITHMIC_ORCHESTRATION.md) | the orchestra: instruments, voices, score mode |
| [The Live Environment](documents/LIVE_ENVIRONMENT.md) | the author's studio and stage setup |
| [Architecture](documents/ARCHITECTURE.md) | how generation works, and the graph |
| [`live/examples/`](live/examples) | six short pieces, 00 to 05 |
| [`live/drumpats/`](live/drumpats) | two hundred grooves, by genre |
| [`live/docs/ORCHESTRAL_CATALOGUE.tidal`](live/docs/ORCHESTRAL_CATALOGUE.tidal) | every instrument across its range |
| [`live/docs/JAZZ_DIAGNOSTIC.tidal`](live/docs/JAZZ_DIAGNOSTIC.tidal) | inside the jazz graph |

### Quick reference

```text
Generate
  s <- lead "C maj" >>= \start -> seek "*" $ cue start $ len 4 $ entropy 0.4 $ gen
  lead "C maj" · lead "Bb 7 (7)" · lead' "Eb Gb Bb Db" · leadJ "Cm7"
  seek "*" · "bach" · "bach:3 debussy:2" · "none"
  gen · gen' · gen''        silent, each bar explained, the arithmetic
  genGrid                   the starting chord, repeated
  genP · genI .. genXI      pentatonic strata first
  genE                      three progressions of triads at once
  genJ                      jazz changes
  attempt 3 12 · viability 0.7             the best of several
  s <- seek "*" $ genFrom s 3 4            bars 3 and 4 again
Contexts ($ tonal ctx)
  hContext · hcKey "0#" · hcRoots "0# fall1" · hcPedal "C" · hcOvertones "E A D G"
  invSkip 1 · consonant · dissonant · hcTristrata "5"
  relStrata "1 1 2 2" · absStrata "I V X" · steer 8          lines of the chain
By hand
  prog (notesToPCs <$> [[C,E,G], [F,A,C]]) · fromChords [[0,4,7], [5,9,0]]
  save "name" s · name = recall "triad" [...] · chordscale s
Reshape
  rotate · excerpt · reverseP · transposeP · fuse · fuse2 · interleave · expandP
  switch · clone · extract · insert
Reports
  print s · chordscaleReport s · genPReport s · genEReport s · overtoneMap s T [pats]
Play
  arrange  (lo,hi) k (-9,9) LAYER voicing (overlapF 0) [patterns]
  arrange' the whole pattern inside each chord
  LAYER    T · S · M · TS · TM · SM · TSM · PT
  voicing  flow · grid · lite · root · fund
  ped "[1@7 0]/4" · cc 1 pat · oct 1 · humanise 2 · swing8 0.62 · swing16 0.57
Harmony in time
  k = iK tempo [nodes] (rep s 1)           rep s 1 · rep s 0.5 · warp "[1 1 2 1]/4"
  rh bar ki dyn s · rh' holds              at seconds ki dyn s · at' holds
  k = lK kinetics dynamics s (rep s 1)     signals in the place of a form
  ki (lo,hi) k pat · slate (lo,hi) k [pats] · kinPick k [pats] · isolate (lo,hi) k
  mark bar k [pats] · mark' seconds k [pats]
Launcher
  launch · setbpm tempo · display "" k · display' "" k · follow · hush
  runSync tempo · runSyncFrom a tempo · runSyncBetween a b tempo · runSyncLoop a b tempo · runWith tempo · stopSync
  preroll 4 d · metronome 4 d · tempi [bars a b $ bpm t]
Groove and lines
  subKick d k root (length, subOn, subOff, kick) · subKick' with a list in each place
  kick · snare · hhcl · hhop · ride · click        a rhythm each, channel 10 · hh "[1 1 2 1]": 1 closed, 2 open
  lineHarmony d k root ["~", "[1 2 3 4]/4"]
  composite (lo,hi) k T [pats] · harmonics E (lo,hi) k T [pats]
  (rhythm, contour, motif) = (son32, "[3 2 1 0]/4", rhythm >:< contour) · retro · mirror 3
Score
  key = inKey D "major" · fuse [keys] with warp        key signatures
  note (degrees M 1 k "...") · flute' M 1 "p" k "..."
  score [bars 1 4 $ ..., bars 5 8 $ ...] · assemble "|: 1-4 :| 5-8"
  orn "[~ tr ~]" "[2 1 0]" · dyn "mf" · ramp 1 1.3
  wind = section piece "wind" · solo "strg" · mute "wind"
Orchestra
  flute T (lo,hi) k vl flow Soprano                    Soprano · Alto · Tenor · Bass, 8va 15va 8vb 15vb
  voiceLines {_vl = "~", soprano = "...", bass = "..."} · soprano' and divisi2
  # pizz · # spicc · # marc · # legg · # arco
  timpani · bassdrum · snaredrum · triangle · tambourine · crashcymbal · tamtam
  harpsichord T (lo,hi) k vl grid Continuo · continuo, basso, style, suspend, graces
```
