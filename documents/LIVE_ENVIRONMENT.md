# The Live Environment

This is the rig the project is written and performed on, written down — the editor and
boot chain, SuperCollider, the launcher, and the instruments behind the MIDI channels:
the MPC programs, the AIRA units, the Moog and soft-synth channels. It is not a
requirement and not a canonical setup — the library is ordinary TidalCycles code and will
run from any editor, any boot file, any sound source behind a SuperDirt MIDI target named
`thru` (every line plays through it; `live/superdirt_startup.scd` binds it). What genuinely has to be installed
is short, and it lives in [README.md](../README.md) under `## Installation`.

What earns a document is everything around that. A handful of these choices are
load-bearing in ways that stay invisible until they break, one of them fails by *looking
like it worked*, and until now the whole arrangement existed only as source comments and
a shell function on one machine. So: a worked example, with the reasoning attached.

---

## The signal chain

```
Pulsar ──spawns──> ghci ──> TidalCycles ──OSC──> SuperDirt ──MIDI──> Roland JV-1010
   │                          │                     │
   │                          │                     ├──> 12 Step LED display (CC 20+, 50-53)
   │                          │                     └──> AIRA S-1 / P-6
   │                          │
   │                          └──cF──> Q-Link controller (ch 10, CC 100-111, via OSC 6010)
   │
   ├──/editor/highlights (6013)──> event highlighting in the buffer
   └──/ha/cues (6014, from `display`)──> ha-cues: where the piece is, in the code
```

Tidal never touches audio hardware here. Every sound is MIDI, sent through SuperDirt's
`thru` device to whichever module the chain holds. SuperCollider is doing MIDI routing
and LED state, not synthesis. The orchestral channel maps are in
[ALGORITHMIC_ORCHESTRATION.md](ALGORITHMIC_ORCHESTRATION.md) (JV-1010) and
[NANOSYNTH.md](NANOSYNTH.md); the studio rig's is below.

### Three programs on one port

There is one MIDI stream and one 16-channel space, and three complete configurations
compete for it. They are not performed together:

- **The home orchestra** — the Roland JV-1010, sixteen pitched instruments and a drum kit,
  aimed at simulated orchestral writing. Library-fixed map in
  [ALGORITHMIC_ORCHESTRATION.md](ALGORITHMIC_ORCHESTRATION.md); `rig = jv1010`, the boot file's default.
- **The studio orchestra** — the Alesis NanoSynth, one section per channel behind the same
  instrument functions, reached through a CME U6 that splits the iCA4+ DIN to the MPC and
  to the nano (everything, both) and merges the MPC's own out into the nano line; the
  Mother-32 joins it on channel 6 through the MPC's CV out. `rig = nanoSynth` in that machine's `live/local/rig.hs`, then `setupRig` once after power-up to
  send the module its patches and mix ([NANOSYNTH.md](NANOSYNTH.md)). Chain below.
- **The studio rig** — soft synths, the Moog DFAM and Mother-32, the MPC programs and the
  two AIRA units, aimed at contemporary and jazz material. Map below.

Only one is loaded at a time, so the maps overlap freely and nothing needs renumbering.

### A second port

A module on the interface and soft synths inside the Mac can be played in one session,
each with all sixteen channels. Where the IAC bus (`IAC Driver Bus 1`) is present beside
the port bound first, SuperCollider takes it as a second port, and a channel's block of
sixteen names its port: 1 to 16 are the first, 17 to 32 the second. Every orchestral
instrument, the MPC lane and any `# ch N` written so far are on the first.

A line for the second port adds `syn` to its channel:

```haskell
let o = ch $ syn |+ 3                      -- channel 3 of the second port
note "0 4 7" # ch (syn |+ 3) # legato 1    -- inside a chain it keeps its brackets
```

`syn` is the port, and a channel on it is a number added inside `ch`. With the `$` or
the brackets left out, `ch syn |+ 3` reads as `(ch syn) |+ 3` and is refused when the
pattern is sent; `# ch 3 |+ syn` does not type-check. A plain number past 16 is the same
channel (`ch 19`). Where a machine has one port (no interface plugged in, or Linux, which
has no IAC bus) the second block plays on it, so a piece written for the second port
needs no change there. `hush` and `panic` silence both; MIDI clock, Start and Stop go to
the first.

Synths heard through audio buffers sound a little after a module on the wire.
`portLag 1 0.015` holds the first port back 15 ms (`portLag 2 …` the second). Once the
two meet on a beat the lag is kept in `live/local/ports.scd`, as `~portLag.(1, 0.015);`,
which SuperCollider runs at every start.

### Studio rig channel map

Every channel has exactly one owner. A block sets its channel with the `ch N` postfix; the
library carries no launcher-named wrappers, because a block and a wrapper of the same name
shadow each other in the session.

| ch | block | orbit | patch / device |
|---|---|---|---|
| 1 | `grnd` | `piano` | grand piano (soft) |
| 2 | `mini` | `moog` | Minimoog pad (soft) |
| 3 | `mdf` osc1 | `moogDFAM` | Moog DFAM |
| 4 | `mdf` osc2 | `moogDFAM` | Moog DFAM |
| 5 | `steptrig` | — | DFAM step trigger |
| 6 | `m32` | `moogMother32` | Moog Mother-32 |
| 7 | `jura` | `juno` | Juno poly bells (soft) |
| 8 | `walk` | `lineHarmony` | bass line |
| 9 | `k909`, `kgrv` | `909kit`, `grooveKit` | drum machines (JV drum map, channel overridden) |
| 10 | `subk`, `kmpc`, `count`, `metronome`, `preroll`, `display`, `kmap`, `rc10`, `dkit` | `subKick`, `mpckit`, … | MPC sub/kick + kit; 12-step LEDs and display (fixed); harmonic state for the X3 mapper (notes 108–119); RC-10R looper lane (CC 70–84) and drum lane (CC 33–48, `dkit`); inbound: Q-Links and the 12 Step pedal (CC 100–111) |
| 11 | `hmnx` | `hmnx` | MPC natural-harmonics keygroup |
| 12 | `slce` | `slce` | MPC misc-sample kit (pads 1–16 = MIDI 36–51) |
| 13 | `s101` | `s101` | Roland S-1 synth voice (`s1chan`, all `s1` controls + program) |
| 14 | `gnlr` | `gnlr` | Roland P-6 G.CH — granular engine (`p6granChan`; every `p6` control defaults here) |
| 15 | `smpl` | `smpl` | Roland P-6 S.CH — the 48 pads at fixed pitch (`p6trigChan`) |
| 16 | `auto` | `auto` | Roland P-6 Auto CH — focused pad played chromatically; shares 16 with the P-6's device-fixed program change |

Device side: DFAM's MIDI-to-CV on 3/4/5, Mother-32 on 6, S-1 on 13, P-6 Auto/S.CH/G.CH =
16/15/14 (program change fixed at 16). `hush` lifts CC64 on 10 (`subPedalOff`) and 11
(`hmnxPedalOff`) and sweeps all 16 via `allNotesOff`. The boot file binds `d01` to `d16` and
`d1` to `d9` as streams with the IDs 1 to 16 and 101 to 109. An ID sets no channel and no
orbit, so a pattern on one still names its own `# ch`.
`launch` silences every stream but the MIDI clock, and `hush` is `launch` plus the two pedal
lifts, the kick's lamp put out (CC 32 on 10) and `allNotesOff`. `hush'` stops every stream, the
clock included, and so sends MIDI Stop: the hardware is not left running on a clock that has
gone. It then lifts the pedals, puts the lamp out and closes the panel. `panic` is `hush'`
followed by `allNotesOff`: the streams are silenced first, so nothing sounds again behind the
notes-off.

`p` asks a pattern for what it is about to play before it sends it. One that raises an error
is refused at the prompt (`⚠ <stream> not sent: …`) and its stream keeps what it had; Tidal's
own answer to an error met in play is to step every stream back, the clock among them. Each
stream keeps its last three patterns, as far back as a transition reads. `solo` leaves the
clock running: the streams that carry it (`transport`, `t`, the display clock and the count-in)
are soloed with any stream and released with the last `unsolo`.

### The AIRA program

Four performable layers on channels 13–16, one Pulsar snippet each:

| block  | device / layer                         | channel    | CC prefix |
|--------|----------------------------------------|------------|-----------|
| `s101` | S-1 synth voice                        | 13         | `s1`      |
| `gnlr` | P-6 granular engine                    | 14 (G.CH)  | `p6`      |
| `smpl` | P-6 pads, 48 one-shots at fixed pitch  | 15 (S.CH)  | —         |
| `auto` | P-6 focused pad, played chromatically  | 16 (Auto)  | `p6`      |

Set the S-1 to MIDI channel 13, and the P-6's Auto / S.CH / G.CH to 16 / 15 / 14; the P-6's
program-change channel is fixed at 16, so the auto layer shares it. The three P-6 channels
are received independently, so `smpl`, `auto` and `gnlr` sound together and share only the
unit's voice pool.

The P-6 has **one** control-change set, received on either its granular or its auto
channel, so every `p6` control serves both layers. Each defaults to the granular
channel; a postfix channel retargets it, since `#` takes values from the right:

```haskell
, p6cutoff (lfo saw 0.2 0.9) # ch 16     -- the same control, on the auto layer
```

`auto` and `gnlr` read whatever is focused on the unit — the selected pad and the
selected pattern — so the layer is chosen at the hardware and the material is driven
from the pattern. `p6src` is the exception: it selects the granular source over MIDI,
which is what makes that layer sequenceable rather than hand-picked.

The maps and the composite controls (`p6scrub`, `p6cloud`, `p6chaos`, `p6src`,
`p6env`; `s1chord`, `s1env`, `s1mix`) live in `Harmonic.Interface.Tidal.Devices.S1`
and `.P6`.

## Studio MIDI chain (NanoSynth)

One DIN out of the iCA4+ carries Tidal's `thru` stream; a CME U6MIDI Pro splits it and
merges the MPC back in. The X3 note-mapper is a home-rig device and is not in this chain.

```
laptop ─USB─ iCA4+ ─DIN out───────────► U6 MIDI In 1
MPC MIDI OUT ─────────────────────────► U6 MIDI In 2

U6 MIDI Out 1 ◄ In 1, everything                   ──► MPC MIDI IN     (service lane + whatever the MPC records)
U6 MIDI Out 2 ◄ In 1 + In 2, everything            ──► NanoSynth MIDI IN
U6 MIDI Out 3 ◄ In 2, everything                   ──► iCA4+ DIN IN    (the Q-Link / 12 Step return, CC 100-111 ch 10)

MPC CV OUT ◄ ch 6 (an MPC CV track)                ──► Mother-32        (the nano holds the blank program on 6)
```

Unlike the home rig's X3, which passes only the MPC's own channels across USB, the U6 sends
the whole stream to the MPC (Out 1): the MPC filters by track, so this costs nothing and lets
it record any channel.

The rules the U6 preset (`nano studio`) encodes, and why:

- Out 2 carries channel 10 too, because the nano's kit on 10 is the orchestra's percussion
  (`crashcymbal` 49, `ridecymbal` 51, `tambourine` 54, `woodblock` 76, `triangle` 81, `chimes` 84). The lane is shared by note band: the
  MPC's pads keep 0–32 and `kmap` 108–119, the kit answers from 35 and its voices sit
  between. The lane sits below the kit on both rigs: the kit's eight drum pads 0–7 (the
  click on 6), the sub a chromatic octave 12–23 with the kick on 24 (the 12 Step's `nano`
  preset sends the same thirteen notes), "no note" on 11, and the eight `count` pads on
  25–32. So a sub note never strikes a kit drum, and the U6 needs no note
  filter (it has none: its filter is by channel and message type, its mapper by input).
  The CCs of the 12 Step's lamps and display, the RC-10R and the Q-Link return (20–32, 33–48, 50–53, 70–84, 100–111)
  reach the module and are ignored — it answers only CC 1, 7, 10, 11, 64, 91 and 123. No CC
  or program-change filter sits on Out 2: `setupRig`'s bank selects and program changes
  must arrive intact.
- Channel 6 is the Mother-32's, as on the studio map below: an MPC CV track on 6 drives it
  from the stream the MPC already hears, and the nano's 6 is the blank program at level 0,
  so the module never sounds those notes. The DFAM's oscillator keytrack can follow any
  orchestral line the same way (a CV track pointed at that channel); its step trigger has no
  channel of its own under this map. The nano's trombone (11) and pizzicato (12) sit on the
  `hmnx` and `slce` channels, so those two MPC programs are not live with the orchestra; 10
  stays shared by note band as above.
- In 2 never routes to Out 1 (the MPC would hear itself) and In 1 never routes to Out 3
  (Tidal's stream would come back into the laptop). Those are the two loops.
- The MPC's MIDI thru is off, globally and per track: it receives all sixteen channels and its
  out is merged into the nano line, so a thru would double every note at the nano.
- The MPC follows Tidal's clock on Out 1, as before.
- The U6's USB-C is for configuration; afterwards a charger powers it. While it is on the
  laptop its ports appear in CoreMIDI, but the SuperDirt priority list does not name them,
  so nothing changes. A U2MIDI Pro plugged in at the studio would outrank the iCA4+ in that
  list; leave it at home.

## The Symphonic rig (no hardware)

The orchestra on the laptop alone: BBC Symphony Orchestra Discover hosted in Mixbus,
reached over the IAC bus, with the room as a true-stereo convolution on a bus. `livecode
symphonic` declares it (`rig = symphonic`,
[`Devices/Symphonic.hs`](../src/Harmonic/Interface/Tidal/Devices/Symphonic.hs)). The IAC
bus is last in the startup file's MIDI priority list, so Tidal reaches it only when none of
the U2MIDI Pro, the iConnectAUDIO4+, the P-6 or the S-1 is connected.

```
Tidal ─► SuperDirt ─► IAC Driver Bus 1 ─► Mixbus: 21 MIDI tracks, each
                                            Channel Pass ─► BBC SO ─► Master
                                                              └─send─► Hall (convolution, wet) ─► Master
```

The sampler holds one instrument per instance and all sixteen channels arrive on one
port, so each track starts with a filter that passes one channel and one note range
([`channel-pass.lua`](../live/system/mixbus/channel-pass.lua)). A channel can then feed
several tracks, split by register:

| ch | Voice | Tracks (preset → technique) | Notes passed | Keys that sound |
|---|---|---|---|---|
| 1 | flute | Flutes a3 → Long | 12 up | 60–96 |
| 2 | oboe | Oboes a3 → Long | 12 up | 58–90 |
| 3 | clarinet | Clarinets a3 → Long | 12 up | 50–88 |
| 4 | bassoon | Bassoons a3 → Long | 12 up | 34–74 |
| 5 | horn | Horns a4 → Long | 12 up | 33–77 |
| 6 | trombone, basstrom | Tenor Trombones a3 / Bass Trombones a2 → Long | 48 up / 12–47 | 31–74 / 28–67 |
| 7 | continuo | Piano | 12 up | 21–108 |
| 8 | timpani | Percussion → Timpani | 36–62, moved up 12 | 48–74 |
| 9 | contrabass | Basses → Long | 12 up | 24–54 |
| 10 | percussion | Percussion → Untuned Percussion | 48–74 | fifteen keys, below |
| 10 | chimes | Tuned Percussion → Tubular bells | 75–91, moved down 12 | 61–79 |
| 11 | harp | Harp and Celeste → Harp | 12 up | 24–104 |
| 12 | `# pizz` | Basses / Celli / Violas / Violins 1 → Pizzicato | 12–44 / 45–56 / 57–71 / 72 up | 24–54 / 36–82 / 48–90 / 55–97 |
| 13, 14 | violin1, violin2 | Violins 1, Violins 2 → Long | 12 up | 55–97 |
| 15 | cello | Celli → Long | 12 up | 36–82 |
| 16 | viola | Violas → Long | 12 up | 48–90 |

What the filter settings answer to, each measured on a copy of the session:

- **Keyswitches.** The sampler reads keys 0–3 as technique switches (long, spiccato,
  pizzicato, tremolo). No track passes a note below 12, so a stray low note cannot change
  a track's technique.
- **The timpani** sound an octave below their keys: 48–74 play C2–D4. The track takes the
  notes as written and the filter moves them up twelve.
- **The bells** sound on keys 61–79, inside the kit's keys on the same channel. They are
  written an octave up, clear of the kit, and the filter moves them down: `chimes` is
  note 86, the D5 bell.
- **Pizzicato** arrives on one channel with nothing to say whose it is, so register
  decides. The split points sit where each section's own notes mostly lie across the
  Andante, the Arabesque and the orchestra surface, but the celli keep the notes up to
  G♯3: the violas' plucked notes below A3 are some ten dB weaker than the rest of their
  register.
- **The kit** is *Untuned Percussion – Hits*, one hit a key. Spitfire publishes no key
  map; the keys were identified from the spectrum and decay of each against the
  instruments the library lists:

  | Key | Voice | Rig name | Key | Voice | Rig name |
  |---|---|---|---|---|---|
  | 48 | bass drum | `bassdrum` | 62 | tenor drum | |
  | 50 | bass drum 2 | | 64 | triangle | `triangle` |
  | 52 | military drum | | 65 | castanets | `snaredrum` `k` |
  | 53 | cymbal | `ridecymbal` | 67 | snare 2 | |
  | 57 | tambourine | `tambourine` | 69 | anvil | |
  | 59 | tam-tam | `tamtam` | 71 | piatti | `crashcymbal` |
  | 60 | snare | `snaredrum` `x X a r` | 72 | rattle | |
  | | | | 74 | woodblock | `woodblock` |

  The kit has no roll and no side stick: `r` is one stroke and `k` is the castanets'
  click.

Channel 10 below 48 is the MPC's lane and above 107 is `kmap`; no track's range includes
either. The continuo is the piano: `harpsichord`'s program changes are ignored. Scores
written for one channel per string section (the `nano/` twins) are the ones to play. A
note outside an instrument's sounding keys is silent: the clarinet's low C♯3 is the one
such note in the Andante and the Arabesque.

**Building the session.** Enable the IAC Driver (Audio MIDI Setup → MIDI Studio → IAC
Driver → *Device is online*). Link the scripts into Mixbus's folder and restart it:

```sh
mkdir -p ~/Library/Preferences/Mixbus12/scripts
ln -sfn "$PWD"/live/system/mixbus/{channel-pass,symphonic}.lua ~/Library/Preferences/Mixbus12/scripts/
```

In a new session, Window → Scripting → Script Manager: assign **Symphonic rig** to an
action slot and call it. It makes the 21 tracks with their filters and samplers,
connects each to the IAC port, renames Mixbus 1 to `Hall` and switches every track's
send to it on. It is safe to call again. The sampler exposes no presets to the host, so
each instrument and technique is then chosen by hand in its window, from the table.

A session keeps its own copy of every plugin script, and Mixbus reads the scripts folder
when it starts. So after `channel-pass.lua` or `symphonic.lua` changes: quit Mixbus,
reopen the session, remove the action from its slot, add it again and call it. It
replaces any filter older than the script and reports how many.

Two things the action sets come from measuring the sampler:

- **Level.** The faders are the balance, one level a track in the action's table. The
  sampler's own balance is a full orchestra's, the string sections well above single
  winds; the table puts each voice where the NanoSynth's mix has it, so a piece's marks
  and its launcher's `d` mean here what they mean on the other rigs. It was measured on
  copies of the session against the nano's levels, each track at the notes the pieces
  play on it, because a sampled section is uneven by several dB from note to note. The
  timpani set the ceiling: one stroke at full velocity peaks 3 dB under full scale on the
  master. A new track takes its level. Faders that all stand at one level take the
  balance when the action is called; once any has been moved by hand, the action asks
  before putting them back.
- **Dynamics.** The sustained techniques ignore velocity and take their loudness from
  CC 1. On those tracks the filter sends each note's velocity as CC 1 ahead of it
  (*Velocity to CC1*), which gives about 11 dB between velocity 20 and 127. Struck and
  plucked sounds follow velocity themselves.

The engine must play to the speakers or headphones, not to a loopback device. If the
meters move and nothing sounds, look at Window → Audio/MIDI Setup first.

If a sampler window shows *Error #4*, its samples are not on disk. In the Spitfire Audio
app: the library's cog → Reset → Entire Library → **Install**. Repair does not fetch them.

**The room.** [`make-halls`](../live/system/mixbus/make-halls) writes one Mixbus plugin
per impulse-response pair, each a true-stereo convolver (the left source and the right
source each into both microphones, summed), and an action, **Halls onto the Hall bus**,
that places them all on the bus with only the first switched on:

```sh
live/system/mixbus/make-halls --predelay 60 --gain -13 "/path/to/Concert Hall L.wav"
```

The halls sit in series, so one is on at a time: switch between them to compare. A
track's send level to `Hall` is that voice's share of the room. The sampler's own reverb
(CC 19) is turned off on every channel by `setupRig`; `symphonicReverb` holds the
per-channel amounts for a voice that wants some back.

`setupRig` also puts the sampler's own expression (CC 11) and gain (CC 7) at rest on
every channel. The balance assumes both are there, and a controller that moves one
leaves it moved: Mixbus saves it with the session, and a horn left at no expression is
nearly silent the next day.

**Sample rate.** On macOS SuperCollider takes the rate the device already runs at, so a
Mixbus session at 48 kHz, where the impulse responses are native, is not re-clocked.

### The pad matrix (`pads`)

With an MPC Studio mk2 connected (no driver, none of the MPC software running), its
sixteen pads play the mode in force on any of the rig's instruments:

```haskell
pads "harp"      -- or "continuo", "violin1", "cello", "horn" …
padsCh 6         -- a channel by number
padsCh 0         -- off
```

The layout is a third up each row and a fourth across each column, two octaves from the
bottom-left pad, with the two corners eased so the scale runs unbroken:

```
 A  D' G' B'
 F  B  E' A'
 D  G  C' F'
 C  E  A  D'        (C major)
```

A named instrument's pads start on the C that puts their two octaves best inside its
range (`pads "contrabass"` on C2, `pads "flute"` on C4, `pads "violin1"` on C5); a
numbered channel's start on C3. The anchor is the letter, not the tonic. The bottom-left pad is always some C and the
mode supplies each letter's accidental, so the hand keeps one shape in every key and a
pad only ever moves by its accidental. The pads are lit by the harmony: the chord's root
white, chord tones bright turquoise, the pentatonic as faint as the pad goes, the rest of
the mode unlit.

**A blend on the pads.** `pads` also takes several instruments at once, each a line
with its own steps, written as a block's lines are:

```haskell
unisono = do
  let vl = voiceLines {_vl = "~"
        , soprano = "0"            -- the pad's own note
        , alto    = "1"            -- one step of its layer above it
        , tenor   = "[0 1]*4"      -- trills while the pad is held
        }
  blend
    [ line "violin1"  M (0,1)   vl Soprano8va
    , line "horn"     M (0.4,1) vl Soprano
    , line "clarinet" T (0,0.4) vl Alto
    ]

  ,pads unisono          -- in a launcher
```

- **A step is counted from the note under the finger**, through the line's layer: `0` is
  the pad's note, `1` the next chord tone above it on `T` or the next note of the mode on
  `M`, `-1` the one below. This is not a block's degree, which indexes a voiced chord.
- **The voice** picks the line and its octave (`Soprano8va`, `Bass8vb`), as in a block.
- **The band** is a block line's: the line sounds while the kinetics are inside it, so
  the blend under the hand changes as they move, through a form or under the touch
  strip. A pad keeps the lines it was struck with until it lifts.
- **Steps that are a pattern** play in tempo from the strike until the lift, each note
  reading the harmony then in force. One note as long as its pattern (`"0"`, `"1"`) is
  held, not struck again.
- **The first line leads**: the pads and the bank octaves sit in its range. A note
  outside another instrument's range is left to the rest.
- A line takes no `k` and no voicing function: the pads follow the piece's own
  kinetics, and a pad's note is not voiced.

`pads "oboe"` is a blend of one line on `0`. An instrument on the pads is best left
alone by the surface: on the Symphonic rig a sustained voice's dynamics are one
controller a channel, and a scored line there resets the hand's swell at each note.

Three more of its controls are in use:

- **Pressure.** A pad's strike sets its loudness. Pressed harder than it was struck, the
  pad sends its pressure as CC 1 and the loudness follows the finger, up and back down,
  until it lifts. On the Symphonic rig that is the sustained instruments' dynamics, so a
  held oboe or string note can swell and fade. With several pads held the hardest pressed
  leads, since the controller belongs to the channel. It goes to every instrument of a
  blend, and a pattern's later notes are struck at it.
- **Pad Bank D, C, B, A** are four octaves, D the lowest, placed across the instrument's
  range with its starting octave among them. While the pads are on all four glow white
  and the one in force is red. Pressing the jog wheel returns to the starting octave.
- **The touch strip** is a control Tidal reads, `strip`, 0 at the bottom to 1 at the top,
  held where the finger leaves it: `k = lK strip strip s r` plays kinetics and dynamics
  from it. Its nine lights show where the kinetics stand. Through a form with a length
  (`iK tempo form r`) they fill from the top down, the start at the top, and the strip is
  not an input. Where kinetics are a level, one light sits at the level with a short
  trail as it moves.

The studio's four Q-Link values are on the MPC Studio too, each on a control that suits
a different move. They are the same four controls in Tidal (`qlink1`–`qlink4`, or `q1`
`q2` `q3` `p4`), work whether or not the pads are on, and show in the launcher
terminal's status line:

| Value | Control | Behaviour | Lamps |
|---|---|---|---|
| 1 | jog wheel | a rotary: a slow turn moves a quarter of the range, a flick most of it | none |
| 2 | `−` `+` | ramps while held, the whole range in 16 s. Tune held with `+` (Shift with `−`) doubles the ramp, the opposite one halves it, and letting go of the ramp first snaps to that button's end. Alone, Shift is 0 and Tune is 1; `−` and `+` together are 0.5 | `−` `+` dark at the end they cannot pass, both bright at 0.5; Shift bright at 0, Tune at 1 |
| 3 | the ten transport buttons | tenths: Rec 0 … Play Start 0.4 along the bottom, `<` 0.5 … `>>` 0.9 above; a double tap on `>>` is 1 | a bar: dim below the value, bright at it, all bright at 1 |
| 4 | the eight buttons above them | eighths: Main 0 … Tap Tempo 0.375, Mode 0.5 … Undo 0.875; a double tap on Undo is 1 | the same |

`ten` and `eight` read the two rows as whole numbers, 0–9 and 0–7 (`ten + 1` counts
1–10), and `over q3 [a, b, c]` steps any list under a row. A row can be the harmony too:
`k = lK strip strip s (eight + 1)` holds the progression on the bar the eight buttons
name.

The pads follow the piece while a launcher's `display` runs: its thread sends the layout
([`Devices/MPCStudio.hs`](../src/Harmonic/Interface/Tidal/Devices/MPCStudio.hs)) to the
bridge, [`live/system/mpc-studio.scd`](../live/system/mpc-studio.scd), which SuperCollider
loads at startup when the device is present. Without a `display` they play C major. A
pad held across a change of harmony ends on the pitch it began on. The bridge sends the
device one system-exclusive message only, the pad colour; the button and strip lights
are plain control changes.

## The MPC programs

Three programs on one MPC, one channel each, as the map above shows. They are the
studio rig's own instruments — none of them is a JV-1010 voice.

### Channel 10 — sub and kick (`subk`, `kmpc`)

`subKick` routes via the `"thru"` device on MIDI channel 10 to the MPC sub/kick program; the same channel carries the 12-step's LED and display feed (`display`, see `live/system/led-coordinator.scd`).

#### Note Mapping

MPC note names count from C-2 = MIDI 0.

| Part | MIDI Note | MPC note |
|------|-----------|-------|
| Sub  | 12–23 | C-1–B-1 (pitch class → MIDI, mapped from harmonic root) |
| Kick | 24 (fixed) | C0 |
| Silence (no sample) | 11 | B-2 |
| `count` 1–8 (`kmpc`) | 25–32 | C#0–G#0 |

`count` lights one pad per chord selected, 1 to 8; a selection past 8 lights the eighth.

Sub pitches are normalised from the progression's harmonic root pitch class: `pitch_class + 12`. The layout is the same on both rigs: it sits below the NanoSynth's kit (which answers from 35) and below the JV-map kit's upper set (60–80), so one MPC project and one 12 Step preset serve home and studio.

#### Note durations (no CC64)

Each sub note is held by its own duration, and the sub is one voice: a note ends at the
first of the next manual off (`subOffPat`), the next sub note, and, for `maxDur < 1`, its
own onset plus `maxDur` of a bar. It is emitted with `legato 1` so the MIDI note-off lands
exactly on that end (`holdToNext`). One note's end never falls inside another, and no note
is held for more than two bars. No CC64
is emitted: the MPC sub program does not treat the sustain pedal as a damper (a MIDI
note-off arriving under a held pedal is stranded and survives CC64=0 and All-Notes-Off;
an external keyboard reproduces it), so holding by pedal cannot work on this hardware.
`subPedalOff` in `launch'`/`hush` still lifts the pedal defensively.

#### Voicing Cache

Voicings are pre-computed once at construction time (not per TidalCycles frame). All unique progressions in `kProg k` are resolved upfront; the per-frame lambda does a lookup instead of running the voice function. This eliminates hundreds of redundant computations per second in full orchestral mode.

#### Usage

```tidal
subk f k d = p "subKick"
  $ f
    $ subKick d k root (maxDur, subOnStr, subOffStr, kickStr)
```

- `fund` is the harmonic root whatever the inversion; `root` is the bass
- Sub group gates at `(0.1, 1)`, kick at `(0.2, 1)` via `ki`
- `maxDur < 1` is the longest a note lasts, as a share of a bar; at `maxDur >= 1` a note is held until the next note or the next manual off (two bars at most)

`subKick'` takes a list in each of the four slots and walks every list across the
kinetics range on its own grid — N items split 0–1 into N equal windows, as `kinPick`
does for `lineHarmony`, a shared edge belonging to the upper window — so the sub grows and
relaxes with the form. A one-item list means "always"; `subKick` is the all-singletons case.

```tidal
subk f k d = p "subKick"
  $ f
    $ subKick' d k root
      ( [ 1, 1/2, 1/4 ]                                   -- held -> 2 beats -> 1 beat
      , [ "[1]/2", "[1(3,8)]/2", "[1(3,8,<0 2>)]" ]       -- onsets, sparse to busy
      , [ "[~]", "[~ ~ ~ 1]/2" ]                          -- manual offs
      , [ "1*4", "[1*4, 1(3,8,<0 2>)]" ]                  -- kick
      )
```

### Channel 11 — natural harmonics (`hmnx`)

`hmnx` is the Harmonic Algorithm's own instrument: the harmony rendered as **natural
harmonics of the Electric Contrabass Cittern** (strings A2 E3 G3 B3, lever to C4 — thesis §2.1) through the MPC
harmonics keygroup on **MIDI channel 11**. The keygroup is pitch-accurate — each sampled
overtone sits at the note number of its true sounding pitch — so the keygroup, not the
code, decides what can sound.

#### Strings and partials

The four playable partials of the 2016 thesis — octave, fifth, double octave, third
(partials 2 3 4 5) — sit at `+12 +19 +24 +28` from a string's fundamental:

```
open A2 = 45 → 57 64 69 73        open B3 = 59 → 71 78 83 87
open E3 = 52 → 64 71 76 80        open C4 = 60 → 72 79 84 88   (the B string, Hipshot lever at C)
open G3 = 55 → 67 74 79 83
```
Shared pitches (one sample each): 64 (A/E), 71 (E/B), 79 (G/C), 83 (G/B). Playable pitch
classes `{0,1,2,3,4,6,7,8,9,11}` — F and B♭ are unreachable and are simply omitted.
The union of these pitches is the *composite overtone series* the patterns index. Pitch
names here are scientific (60 = C4); the MPC and MIDI Monitor display one octave lower.

#### `composite` — the composite overtone series, indexed

`composite :: (Double,Double) -> IK -> Layer -> [Pattern Int] -> Pattern ValueMap`

The instrument is fixed on the backend as `ecbc` — A2 E3 G3 and the top string in both lever
positions, B3 and C4, exactly what the MPC keymap holds — so no launcher states a tuning.
Its *composite overtone series* (thesis §2.2) is the union of every string's harmonics:
`57 64 67 69 71 72 73 74 76 78 79 80 83 84 87 88`. Per bar it is filtered to the pitch
classes the layer voices (`T` chord tones, `S` pentatonic) and compressed to `0, 1, 2 …`
ascending; the ints loop by floor-mod, so `"[0,1,2]"` is the three lowest available tones
from the bottom up and `"[-1,-2,-3]"` the three highest from the top down, whatever size of
structure is in play (one tone answers every int; a bar with no instrument tone rests). A
class present in two octaves is two ints. Never an octave wrap — fixed sample pitches.
Polyphonic. The harmonic context is the only limit on the space; no voice function or
progression modifier applies (flow and grid voice the same classes).

#### `harmonics` — one string, the same ints

`harmonics :: NoteName -> (Double,Double) -> IK -> Layer -> …` is `composite` restricted to
one string of `ecbc` (A E G B C): the same int → pitch mapping, but only pitches that string
can sound pass — the rest are silent, not remapped. A string block therefore isolates or
mutes a string and owns its sustain (`mono'` within the string: a new harmonic damps the
previous, as on the instrument). Shared pitches across string blocks double into resonance.

#### `overtoneMap` — read the ints off the instrument

`overtoneMap s T ["[0,1,2]/4"]` takes a progression context and the layer the block plays
and prints, per chord, the basic series `0..n-1` with pitch, MIDI number and sources in
thesis notation (`A2 / E1` = A string overtone 2 or E string overtone 1; OT1 the
fundamental's class, OT2 the fifth, OT3 the third), the top-down alias beside each int, and
the contour's ints resolved per chord. `overtoneTable` is its pure core (pitch classes in,
rows out); `compositeSeries ecbc` is the keymap.

#### The instrument is a launcher block

```haskell
hmnx f k d = p "hmnx" $ do
  let o   = ch 11
      pat = "[0,1,2]/4"                     -- ints into the composite series: bottom-up; "[-1,-2,-3]/4" top-down
  f
    $ stack [silence
       -- --
      ,composite (0,1) k T ["~"
        ,pat
      ]# o |* vel 0.8
       -- -- per string (A E G B C): same ints, only that string's tones sound (isolate / mute / intra-string sustain)
      -- ,harmonics A (0,1) k T ["~"
      --   ,pat
      -- ]# o |* vel 0.8
       -- --
      -- ,cc 64 "[1@63 0]" #o                 -- damper: accumulation
       -- --
    ]# legato 1 |* vel d
```

- **Sustain** is the outer `# legato`; **CC64** is one global damper for the whole
  instrument (harmonic accumulation), independent of legato. `hmnxPedalOff` lifts it in
  `launch'` / `hush`.
- **Shared pitches** across string blocks are handled by SafeMIDIOut (re-articulate,
  reference-counted note-offs) — no dedupe.
- **`mono'`** (`retrig`) is general: latest-note-priority monophony, the opposite of
  Tidal's first-note `mono`. Set a keygroup mute group per string on the MPC for a
  hardware guarantee regardless of legato.

### Channel 12 — sample pads (`slce`)

A default MPC drum program: pads 1–16 on MIDI 36–51 (bank A), further banks of sixteen
above it — `padbank n b` is pad `n` of bank `b`, `pad n` is bank A. The six speech samples
(~30 s each) are placed on the form with `mark` / `mark'`: once per form loop at a bar (as
numbered as for `rh`, bar 1 = the start, as the 12 Step shows) or at a second, not kinetics-gated;
rhythmic use goes through `slate` as on any kit.

```haskell
slce f k d = p "slce" $ do
  f
    $ stack [silence
      ,mark 33 k [silence, padbank 1 1 |* vel 0.9]          -- the drop
      ,mark' 250 k [silence, padbank 1 2 |* vel 0.9]        -- 4:10 in, bank B pad 1
      ,slate (0.2,1) k [silence, struct "1 ~ ~ ~" (padbank 4 1) |* vel 0.9]
    ] |* vel d
```

MPC side: the speech pads One Shot; one mute group across them if a later cue should cut
an earlier one.

---

### Harmonic state for a note-mapper (`kmap`)

`kmap` holds the current chord's pitch classes as MIDI notes **108–119 on channel 10**, one
note per pitch class, each for the length of its chord. A MIDI device downstream reads them
as the harmony to lock a played keyboard to: every key is moved to the nearest pitch in the
set. The rig's device is an external MIDI interface, the MiDiNiNjA X3, which sits between the
laptop and the MPC. It consumes these notes, so the MPC never receives them. Its firmware is
in [`firmware/x3/`](../firmware/x3/README.md).

The X3 also splits the laptop's stream. Tidal's JV channels go straight to the JV-1010,
and only the MPC's own programs (channels 7 and 10) cross USB to the MPC, which feeds the
JV with human input: the mapped keyboard, its pads and sequences. Channel 7, the continuo,
goes both ways, so the MPC's `grnd` program can stand in when the JV is off. The home
U6MIDI hub carries the X3's Out A on to the JV and the laptop, and its preset filters
channel 10 out of the JV's feed: the MPC's Q-Link and pedal CCs (100–111 on channel 10)
and the X3's own channel-10 traffic depend on it, and it is why the JV's Perform Ctrl CH
is 16. The studio rig has no X3: its U6 sends the whole stream to the MPC and the MPC filters by track (see
"Studio MIDI chain (NanoSynth)" above).

```haskell
,kmap f k T          -- in the launcher's mapM_ list
```

`harmonicState` (`Harmonic.Interface.Tidal.Bridge`) builds the stream; BootTidal binds it to
the `kmap` pattern slot (`kmap f k lyr = p "kmap" $ f $ harmonicState lyr k`), which `hush`
silences.

- **The layer is the performance choice.** `T` locks to the triad, `S` to the strata
  partner, `M` to the mode, and the combinations (`TS`, `TSM`, …) to their unions. The set
  can be any size, from one pitch class to all twelve.
- **The degree indices 0–11 cover any chord size.** `lite` voices the layer, indices past
  the chord's size wrap into the octaves above, and `|% note 12` folds every tone into one
  octave, placed at 108–119 (pitch class = note mod 12). Indices that fold onto a pitch class already sent are dropped, so each pitch class goes out once per chord.
  Each set leaves 7/64 of a cycle (`stateLead`) ahead of its chord.
- **The structure follows the chord grid** (`snd k`), so two chords in a bar give two held
  sets. The launcher's `f` is applied, so a time-stretching `f` keeps the state aligned
  with the instruments. Swing leaves chord onsets in place, because they fall on bar
  downbeats.
- **Channel 10, notes 108–119, is clear of everything else on that channel.** Channel 10 is
  the rig's control lane in both setups: the MPC sub (11–24) and `count` (25–32), the JV-map kit `kmpc` uses
  (0–15, 60–80), `metronome`, `preroll` and `count`, and the 12 Step's CCs. Every other channel is a
  pitched JV-1010 voice in the orchestral setup and would sound the notes.

### The RC-10R looper (`rc10`)

The Boss RC-10R hangs off the X3's third DIN output. Its own switches do the one-off and
stateful work: recording, undo/redo, phrase memories, clearing. `rc10` does the structural
work: placing track starts and stops, breaks, fills and the A/B groove on the form, and
levels that follow it. It follows Tidal's clock, which the X3 sends it alongside the MPC's
copy. The MPC's own regenerated clock jitters too much for the pedal, which time-stretches
its loops to chase every wobble.

```haskell
,rc10 f k $ d 1      -- in the launcher's mapM_ list; the block itself is the `rc10` snippet
```

The block is a stack of four kinds of line:

| line | does |
|---|---|
| `rcGate (0.3,1) k 1` | track 1 enters when the form's kinetics enters the band and leaves when it leaves, like a section at its threshold. Only the crossings send anything |
| `rcFill "[0 0 0 0 0 0 0 1]/32"` | a press on a repeating grid, written like a drum part (here: the last bar of every 8) |
| `mark 33 k [silence, rcPattern "1"]` | a press once per form loop, at a bar |
| `rcLoopLevel (kDynamic (fst k) * d)` | a level following the form's dynamic, sixteen updates per bar |

Presses: `rcTrk1` / `rcTrk1Stop`, `rcTrk2` / `rcTrk2Stop`, `rcStop` (both tracks),
`rcBreak` (rhythm + loops, rest of the bar), `rcRhythmBreak`, `rcRhythm` / `rcRhythmStop`,
`rcFill`, `rcPattern` (the PTN1/PTN2 toggle; the pedal holds the state). Levels:
`rcLoopLevel`, `rcRhythmLevel`, `rcLevel`. Kit: `rcKit 1`–`16`. `hush` silences the
pattern but sends nothing to the pedal, so loops keep playing; stop them with
`once $ rcStop "1"`.

Every message is a control change on channel 10, CC 70–84. The X3 consumes that range and
re-sends it on the pedal's wire, so the MPC never sees it. The pedal's MIDI menu:

| CC | function | CC | function |
|---|---|---|---|
| 70 | TRK1 START | 78 | RHY STOP |
| 71 | TRK1 STOP | 79 | RHY FILLIN |
| 72 | TRK2 START | 80 | RHY DIVISION |
| 73 | TRK2 STOP | 81 | LOOP LEVEL |
| 74 | LOOP STOP | 82 | RHY LEVEL |
| 75 | ALL BREAK | 83 | TOTAL LEVEL |
| 76 | RHY BREAK | 84 | rhythm kit (sent as program change on RX NOTE CH) |
| 77 | RHY START | | |

`RX CONTROL CH` 1, `RX NOTE CH` 2, `SYNC CLOCK` MIDI. For loops arranged as separate
instruments: LOOP TRACK MODE PARALLEL, SYNC SWITCH ON.

### The pedal's drum kit (`dkit`)

The RC-10R's drum kit plays from Tidal straight through the X3, and from the MPC's pads
through an MPC track. A `dkit` block is written with the shared drum
names (`Devices.JV1010`, notes 0–15) and finished by `x3rc10`, which turns each hit into
a control change on channel 10, CC 33–48: CC 33 + pad, value = the hit's final
velocity (`amp` × 127; SuperDirt's 0.4 when unset).

```
Tidal     ch 10 CC 33-48 -> X3 (consumed; pad -> kit note, ch 2) -> Out C -> RC-10R
MPC pads  track "dkit": notes 19-34 -> USB port 3 "Looper", ch 2 -> X3 (pad -> kit note) -> Out C
```

Tidal's lane never crosses USB. The round trip through the MPC intermittently held
every message in flight by 20–36 ms, which was audible as a slipped hit. The MPC's channel 10 pad-mute
(controller mode, note 9) and the X3's button hold silence the lane at the X3; the
MPC no longer sees it.

The MPC track: a MIDI track with output X3 Looper, channel 2; its pads A01–A16 send
notes 19–34 in order (A01 = G-1), with track Transpose 0. They go out on channel 2, so
they never meet the sub and `count` that share those note numbers on channel 10. The kit selected with `rcKit` is the one that plays. The 16
pads (pad 1 bottom-left; RC-10R note in brackets) extend the rig's 8-voice drum map
upward by family:

| | col 1 | col 2 | col 3 | col 4 |
|---|---|---|---|---|
| row 4 | 13 `hhpd` pedal hat (44) | 14 `bell` ride bell (53) | 15 `ftom` floor tom (41) | 16 `kick2` kick 2 (35) |
| row 3 | 9 `ride2` ride 2 (59) | 10 `crash2` crash 2 (57) | 11 `claves` claves (75) | 12 `snare2` snare 2 (40) |
| row 2 | 5 `ride` ride (51) | 6 `crash` crash (49) | 7 `click` side stick (37) | 8 `snare` snare (38) |
| row 1 | 1 `kick` kick (36) | 2 `snap` clap (39) | 3 `hhcl` hat closed (42) | 4 `hhop` hat open (46) |

`ride2` shares note 8 with `cowbell`, and `crash2` shares note 9 with `fm`, which
stays for the analogue kit. Some kits put one sound on two notes: snare 2 is snare 1
in Cajon, Techno and Dance Beats, ride 2 is ride 1 in Drum&Bs, R&B and the Dance
kits, and crash 2 is crash 1 in R&B.

## Pulsar

The editor is [Pulsar](https://pulsar-edit.dev/) with the `tidalcycles` package. Install
it from Settings → Install, or `pulsar -p install tidalcycles`.

### Open `live/` as the project folder — not the repository root

This is the one thing to get right. The plugin resolves both of its important files
against the **first project root directory**:

| File | Resolution order |
|---|---|
| `BootTidal.hs` | `bootTidalPath` setting → **project root** → tidal package data-dir → plugin's own bundled copy |
| `superdirt_startup.scd` | **project root** → plugin's own bundled copy |

Both live in `live/`, so `live/` is what gets opened. The launcher does this for you
(`cd live && pulsar .`).

Open the repository root instead and neither file is found. The plugin falls back to
stock copies, and **the session boots cleanly**: SuperCollider starts, Tidal answers,
`d1 $ s "bd"` works. None of this project's definitions exist, no error is printed, and
the failure looks like a Haskell problem rather than a path problem. That is why
`live/system/bin/ghc-pkg` exists — the tidal-data-dir fallback shells out to `ghc-pkg`, and
without a working one the chain skips straight to the wrong boot file.

The layout follows from that resolution rule. Only the files the plugin resolves by name,
plus the guide you open first, sit at the top level; everything else is one level down:

```
live/
  BootTidal.hs            resolved by name at the project root
  superdirt_startup.scd   resolved by name at the project root
  USER_GUIDE.tidal        the entry point
  examples/               the README's video examples
  docs/                   further interactive guides
  system/                 the rig's machinery — see below
    bin/                  ghci, ghc-pkg, livecode
    pulsar/               config, keymap and snippet reference copies
  drumpats/               the pattern corpus
  local/                  a separate private repository (git-ignored here) and this machine's rig.hs
```

Nothing under `system/` or `docs/` is resolved by name, so those are free to move; the two
files at the top are not.

### Settings

Settings → Packages → tidalcycles → Settings. `live/system/pulsar/config.cson` holds an
annotated copy of the resulting block.

| Setting | Value | Why |
|---|---|---|
| **Interpreter** | `Default (ghc installed through cabal)` | `Stack` hardcodes a bare `stack ghci` with no arguments. The plugin spawns its interpreter with no arguments and quotes the whole command, so there is nowhere to put a flag — the flags have to ride on the executable instead. |
| **Haskell (ghci) path** | `<repo>/live/system/bin/ghci` | The wrapper. See below. |
| **Boot Tidal Path** | *(empty)* | Resolution by project root, as above. |
| **Event highlighting** | on, 20 fps | Highlights each event as it sounds. fps must stay under the denominator of the boot file's `cFrameTimespan`, which is `1/30`. |
| **Show error notifications** | off | Otherwise every line stack or GHC writes to stderr raises a modal notification, including ordinary build chatter. Errors still appear in the plugin console. |
| **SuperDirt → autostart** | on | Starts SuperCollider with `superdirt_startup.scd` from the project root. |

> **Three plugin source edits, all applied by `scripts/pulsar-apply-patches`.** `ppm install`
> replaces the package directory and drops them silently, so run the script after every
> plugin upgrade and restart Pulsar:
>
> - `lib/console-view.js` mirrors the plugin console to the tidal-monitor (`:5151`).
> - `lib/event-highlighter.js` keeps event highlighting alive and draws it as a white underline
>   (see the next section).
> - atom-hydra's `lib/main.js` builds Hydra with audio analysis off and a 60 fps default,
>   and declares `range` so whole-file evaluation runs.
>
> `lib/ghc.js` needs no edit: its `stackPrefix` is reachable only through `case 'stack':`,
> and with Interpreter `default` and a `ghciPath` that branch never runs.

Pulsar omits any setting equal to its schema default when it rewrites `config.cson`, and
`default` *is* the default for Interpreter — so that line may disappear on its own.
Absence means the same thing.

### Event highlighting has a type consequence

With highlighting on, the plugin rewrites **every double-quoted literal** on an evaluated
line into `(deltaContext offset id "…")` before sending it. Tidal's `Stringy` class has
instances for `String` and `Pattern a` but **not for `Text`**. So a library function
taking a `Text` argument fails to typecheck at the prompt, with an error that names
`deltaContext` and not your code:

```
No instance for 'Stringy Text' arising from a use of 'deltaContext'
```

Every user-facing function in this project takes `String` for that reason. It is not a
style preference.

Two smaller consequences of the same rewriting: the regex is naive (`/"([^"]*)"/g`), so
escaped quotes inside a pattern mis-pair; and its exception rule tests the text before
the quote for `p` followed by a space, which anything containing `chop ` or `up `
matches by accident — those strings silently lose their highlight.

**Row 1 is not an editor line.** The plugin maps a highlight back to its literal by the row
`deltaContext` gave it, counted from 1. A literal Tidal parsed itself carries row 1 too:
the boot file's helpers (runSync's MIDI clock, `preroll`, `once $ midicmd …`) and any literal
the exception rule skipped (`warp "<…>"`). The stock plugin reads those as the session's
first evaluated literal. If none exists yet, as when `runSync tempo` runs before any
pattern, it throws inside its animation loop, and highlighting stays dead until Pulsar
restarts. The patch numbers rewritten literals from 1 and skips any id it has no entry
for, so these events light nothing.

### Cues: where the piece is (`ha-cues`)

A launcher's `display order k` starts an info thread that prints a four-line panel into the
tidal-monitor window as each bar begins: the bar, the tempo, and the form's kinetics and dynamic
with their direction into the next bar; this bar's and the next bar's harmony as chord,
pentatonic and mode; and the sounding streams with the range of their written marks and their
direction. A column that changes inside the bar is split into two to four equal parts divided
by `.`, a part repeating the one before reads `//`, and a change off that grid, or a set that
names nothing, reads `complex`; the chromatic key reads `chromatic`. A value fed by a controller
has no known future and reads `·`. Muted streams are left out and a solo leaves only the
soloed. The panel reads the bar through the rehearsal forms, and it and the cues clear when the
piece is over (a silent bar with nothing to come for a whole form loop, and for 32 bars at
least), returning if a stream sounds again.

Event highlighting lights notes. The `ha-cues` package (`live/system/pulsar/ha-cues`,
symlinked into `~/.pulsar/packages` by `scripts/install-macos.sh` and `scripts/install-linux.sh`) lights the structure
around them. The info thread a launcher's `display order k` starts sends its state to UDP 6014 as one `/ha/cues`
message whenever a cue changes. It checks every 20 ms and sends nothing more, so the cost
is a few messages a bar. `launch` and `stopSync` clear the cues. The package lights the
`.tidal` files visible in each pane, and finds its targets by these conventions:

| cue | lights | found as |
|---|---|---|
| a section sounds | its head and its launcher entry | `strg f k d = p "strg"` or `[a, b] = section piece <$> ["a", "b"]`, then any line opening `[strg` or `,strg` |
| the form row | the row, with `bar 4/16 · kin 0.62 ↗ · dyn 0.40 →` after it | the n-th `rh`/`at` node in the file, as written; a one-node form does not light |
| the state | the selected row of the current node's progression | the list under `name =`, one row per line, where `name` is the node's last word (`rh 17 0.3 0.4 s` → `s = recall …`; `rh 1 1 1 key` → `key = fuse […]`) |
| the bar | the block that holds it | every `bars n m` with n ≤ bar ≤ m, the printed bar under `assembleK` |
| the selection step | the word in play | in each `warp "…"` |
| the repeat signs | the bars in play, and the `:|` that will repeat them | in `order = "…"` |

Commented lines never light. One live form, one `warp` and one `order` per file keep the
matches unambiguous. The cues are drawn in white, like the event highlights: a bar at the
left edge of each line in play (section, form row, state, bar), and an underline on each word
in play. `styles/ha-cues.less` holds the styles. The bar, row and order come from
`kBar`, `kRow` and `kOrder` on the form, read at the moment Tidal is playing. Like the event
highlights, they show before the sound by SuperDirt's latency.

A launcher's `,follow` line makes the panes keep up. Each visible file scrolls to the newest
line to light: the `bars` block in a score, a section's head in a file with no `bars`. The
tempo map's rows light with the bar and are not followed. A file with neither, such as a
perform file, stays where it is. The view moves and the cursor does not, so a key pressed
in a file brings its view back to the cursor. Any touch leaves that file alone for a while
and then it is followed again: two seconds after a key or a click, five after the wheel or
the scrollbar. When the piece ends, played out or stopped, a file that following moved
goes back to its cursor, and one touched since stays where it was put. `launch` ends
following, so a launcher with the line commented out does not follow.

### Snippets

`live/system/pulsar/snippets.cson` is the snippet library — type a prefix, press Tab, fill the
tab-stops. Pulsar reads `~/.pulsar/snippets.cson`, so the two must be connected:

```sh
mv ~/.pulsar/snippets.cson ~/.pulsar/snippets.cson.bak
ln -s "$PWD/live/system/pulsar/snippets.cson" ~/.pulsar/snippets.cson
```

A symlink rather than a copy, because a copy drifts. This one had: the installed copy was
two prefixes and two weeks behind the repository, with nothing in the editor to reveal
it — a snippet simply failed to expand. Pulsar reads the link at startup; edits made
while it is running may need a restart to appear.

The library sits on a gradient of liveness. A prepared state file sounds in one evaluation with
everything decided in advance; a snippet brings the structure and leaves the decisions (key,
composer, entropy, patterns) to its tab-stops; a blank page is slowest to sound and leaves every
decision live. A set can move along the gradient, opening from a state file, developing by
snippet and ending on a blank page. A prefix earns its place by preparing a repeated, fiddly
path of syntax around a musical action, not by covering a feature: fewer prefixes leave less to
recall mid-performance, and a line quicker to type than its prefix is to remember stays out of
the library.

### Keys

The plugin ships no keymap, so without bindings evaluation is only reachable from the
Packages menu. `live/system/pulsar/keymap.cson` holds the ones used here — `cmd-enter`,
`ctrl-enter` and `ctrl-cmd-enter` all bound to `eval-multi-line`, `cmd-shift-enter` to
`eval-whole-editor`. On Linux, where `cmd` does not bind, its `.platform-linux` block binds
`shift-enter` to `eval`, `ctrl-enter`, `alt-enter` and `ctrl-alt-enter` to
`eval-multi-line`, and `ctrl-shift-enter` and `alt-shift-enter` to `eval-whole-editor`.

---

## The compiled session

`live/system/bin/ghci` is a wrapper that loads the library as **`-O2` object code** instead of
bytecode. It is the only reason the interpreter setting is `default`.

Why it matters: the cyclic-DP voice-leading solve is the one piece of library code on the
evaluation path slow enough to be heard. Measured on five-tone bars, a cold solve:

| bars | bytecode | `-O2` object code |
|---|---|---|
| 4 | 0.317 s | 0.0065 s |
| 8 | 0.958 s | 0.0212 s |
| 16 | 2.390 s | 0.0528 s |

That is the difference between a launcher that interrupts the music and one that does
not. Voicings are byte-identical either way — this buys speed and changes nothing
musical.

Two details the wrapper exists to get right:

- **The object directory is pinned** to `.stack-work/live-odir`, private to the wrapper.
  Left unset, GHCi writes `.o` and `.hi` **beside each source file**, and every later
  session — plain `stack ghci`, CI, anything — links those instead of compiling. After a
  source edit that is an ABI mismatch, and the errors point anywhere but the cause.
- **`GHCRTS="-N2 -qg"`.** GHCi's RTS is threaded but runs one capability by default, and
  Tidal's clock is a single thread that queries every orbit in one call per tick. Sharing
  a capability with the REPL means a heavy evaluation starves the clock and *all* audio
  stops. `-N2` gives the clock its own; `-qg` drops the parallel GC's stop-the-world
  pauses.

### What a healthy boot looks like

```
Choose ghc base path
 * custom path configured
Ghci command: /Users/…/live/system/bin/ghci
Ghc-pkg command: /Users/…/live/system/bin/ghc-pkg
Choose BootTidal.hs path
 > no custom path configured
 * found in the current directory
 * load BootTidal.hs from /Users/…/live/BootTidal.hs
Listening for external osc messages on 127.0.0.1:6013
Ok, 60 modules added.
[TidalCycles version 1.10.1]
Listening for external controls on 127.0.0.1:6010
Connected to SuperDirt.
theHarmonicAlgorithm V3 boot complete. rig: JV-1010
```

Four things to read out of that:

- `* custom path configured` and the two paths — the settings took. Without them the
  first line reads `> no custom path configured` and the commands are `stack ghci` /
  `stack ghc-pkg`.
- `* found in the current directory` — the right boot file. `* use the default contained
  in the plugin` means the wrong folder is open.
- **No `Compiling` lines at all.** With a warm object cache GHCi links what is already
  built and says nothing. If the cache is cold or `src/` has changed you get one line per
  module ending in `…/live-odir/Harmonic/Config.o`; **if those lines end in
  `interpreted`, the wrapper is not being used.**
- `Ok, 60 modules` rather than 61 — the wrapper targets the library alone, where a bare
  `stack ghci` also loads `app/Main.hs`. Nothing in the live surface uses it, and dropping
  it removes two spurious warnings (`-threaded` incompatible, duplicate `Paths_` module).

The banner reading `1.10.1` against an installed 1.10.3 is a cosmetic bug in Tidal
itself, not a version mismatch.

### After changing `src/`

The first boot after a source change recompiles at `-O2` — roughly 30 seconds for a full
rebuild — and every boot after that only links. Get it over with in a terminal rather
than at the start of a set:

```sh
live/system/bin/ghci <<< ':quit'
```

`stack build` does **not** warm this cache; it writes to its own output directory.

### Rollback

Set Interpreter back to `Stack` and clear the ghci path. That is the whole revert — the
objects are private to the wrapper, so nothing else has ever seen them.

---

## SuperCollider

Pulsar starts SuperCollider itself. [`live/superdirt_startup.scd`](../live/superdirt_startup.scd)
is what it runs, and it is worth reading — it is the only place several rig facts are
recorded. It boots the server (48000 Hz on Linux, the device's own rate on macOS; no input channels, enlarged buffers), starts
`SuperDirt(2, s)` on **port 57120**, skips Dirt-Samples unless `~thaLoadSamples = true` (a MIDI-only rig), then:

- **Picks the audio device by priority** on macOS — `iConnectAUDIO4+`, then the built-in
  speakers — and sets it for both input and output. Left to the system defaults, SC pairs
  the MacBook microphone with whatever the default output is, and when those are two
  devices scsynth exits during start (the console shows `exited with exit code 0` right
  after the driver line) and SuperDirt never comes up.
- **Binds MIDI by priority.** On macOS it walks a list — `U2MIDI Pro`, `iConnectAUDIO4+ DIN`,
  `P-6 MIDI IN`, `S-1 MIDI IN`, `IAC Driver Bus 1` — and takes the first one the system
  actually offers, registering it as SuperDirt's `\thru` sound. Change this list, not the
  patterns, when the interface changes. On Linux the list is `Midi Through` alone, carried
  on to the hardware by an ALSA sequencer connection. Where the IAC bus stands beside the
  port taken, it becomes the second port ([A second port](#a-second-port)), and the
  console says so.
- **Wraps it in `SafeMIDIOut`.** SuperDirt schedules each event's Note Off independently,
  so two overlapping events on the same note cut each other short. The wrapper
  reference-counts note-offs and adds a precautionary one. It is a **class**, so it must
  be installed separately — `live/system/SafeMIDIOut.sc`, symlinked (never copied) into
  `Platform.userExtensionDir` (`~/Library/Application Support/SuperCollider/Extensions`
  on macOS, `~/.local/share/SuperCollider/Extensions` on Linux). Without it the startup
  file aborts before `sc_ready` and the launcher waits with no error.
- **Opens an OSC backdoor** — `OSCdef('/run-code')` on **port 57121**, which interprets
  whatever string it is sent from this machine (a message from any other address is
  dropped). That is how the Q-Link bridge gets injected into a running server.
- **Loads [`live/system/led-coordinator.scd`](../live/system/led-coordinator.scd)**, a passive
  pitch-class LED state machine that observes the MIDI already flowing through
  `SafeMIDIOut` and drives the 12 Step's ring and 4-character display.
- **Writes an `sc_ready` stamp** into the SuperCollider support directory, as its last
  act. The launcher waits on that file.

On a fresh Mac **one** list needs checking: `wanted`, the audio devices in priority order
(and the MIDI priority list, if your interfaces differ). The
`executeFile` call to `led-coordinator.scd` is now self-locating — it resolves against
`thisProcess.nowExecutingPath`, captured at file scope because it is nil inside the
async `s.reboot` closure.

On Linux `s.options.device` should be left **unset**: it names a JACK *server* there,
not an audio device, and `ServerOptions.devices` raises `Primitive '_ListAudioDevices'
failed` because enumeration is CoreAudio/PortAudio only.

---

## The launcher

`live/system/bin/livecode` starts the rig in the order the parts depend on each other:

1. Remove any stale `sc_ready`, so a previous session's stamp cannot be mistaken for this
   one. A Pulsar already open on `live/` is adopted instead of a second being started, and
   its stamp is kept: its SuperCollider is already up and will not write another.
2. Launch Pulsar with `live/` as the project folder; it starts SuperCollider.
3. Wait for `sc_ready`.
4. Inject [`live/system/qlink-bridge.scd`](../live/system/qlink-bridge.scd) through the OSC backdoor,
   using [`live/system/osc-send.py`](../live/system/osc-send.py) (stdlib only, no python-osc needed).
5. Paint the bridge's status line in place, so the terminal doubles as a controller
   read-out.

`livecode jv`, `livecode nano` or `livecode symphonic` first writes the rig into
`live/local/rig.hs`, which the boot file reads; plain `livecode` keeps the last one. Only
the `rig =` line is rewritten, so any other line a machine keeps there stays.

Injecting the bridge rather than loading it at startup means it can be re-injected
mid-session without restarting the server — `livecode --attach` does exactly that against
a SuperCollider that is already up. The bridge is one named responder (`MIDIdef`), so a
second injection replaces the first and keeps the values the encoders hold. Injecting
*early*, before `sc_ready`, fails silently: the OSC lands nowhere and the encoders simply
do nothing.

Ctrl-C closes a Pulsar the launcher started and leaves one it adopted. Where
`local/bin/session-hook` exists at the repository root (untracked, one per machine) it is
run with `start` before the editor opens and `stop` on the way out.

The bridge's last act is `~consoleClear` (defined in `superdirt_startup.scd`), which
posts 40 blank lines so the SuperDirt console panel stays empty — space for a visualiser
behind a translucent Pulsar. The bridge does not echo CC values. Evaluate `sdc` in Tidal to
blank the panel again mid-session; it sends `~consoleClear.value` through the same backdoor.

The `tidal-monitor` window (the Tidal console mirrored by
[`scripts/tidal-monitor/listener.py`](../scripts/tidal-monitor/listener.py)) opens as a
full-width strip along the bottom 5/24 of the primary screen, with no window borders,
scrollbar or cursor, at zoom 2 (two Ctrl++ steps). The placement uses `xdotool`. With
the borders gone, xfwm4 still moves the window with Alt + left-drag and resizes it with
Alt + right-drag. The monitor needs a Linux terminal emulator; on macOS `livecode` starts
none, and `--no-monitor` skips it on Linux.

Ctrl-C stops the session, and with it a Pulsar the launcher started.

---

## Ports

| Port | Direction | Carries |
|---|---|---|
| 57120 | Tidal → SC | SuperDirt; every note and control |
| 57120 | Tidal → SC | `/mpc/pads`, `/mpc/blend`, `/mpc/harmony`, `/mpc/kinetics`, `/mpc/strip` for the MPC Studio (`pads`) |
| 57121 | shell, Tidal → SC | the `/run-code` backdoor (Tidal: `sdc`) |
| 6010 | SC → Tidal | Q-Link values (from the Q-Links or the MPC Studio's wheel and buttons) and the MPC Studio's touch strip (`strip`), read with `cF` |
| 6013 | Tidal → Pulsar | `/editor/highlights` event highlighting |
| 6014 | Tidal → Pulsar | `/ha/cues` and `/ha/clear` from the info thread (`display order k`) and `/ha/follow` from `follow` and `launch`: the `ha-cues` package |
| 5151 | Pulsar, Tidal → monitor | HTTP POST to the tidal-monitor: the plugin console (the `console-view.js` patch) and the bar panel from the info thread |

---

## When it goes wrong

**Everything boots, nothing is defined.** The wrong folder is open. Check the plugin
console for `* found in the current directory` — if it says `* use the default contained
in the plugin`, it is running stock TidalCycles with none of this library.

**`No instance for 'Stringy Text'`.** Event highlighting rewriting a string literal into
`deltaContext`. The function being called needs a `String` parameter, not `Text`.

**The boot file is mangled, or `:{` blocks error.** The plugin only uses `:script` when
the boot path contains **no spaces**. With a space it falls back to feeding the file
block-by-block, split on blank lines, stripping only the first `:{`/`:}` per block. Keep
the repository somewhere without spaces in the path.

**Linker errors in a plain `stack ghci` session.** A stale object directory. Only the
wrapper should ever be given `-fobject-code`, and only with `-odir` pinned; if objects
have leaked into `src/`, `find src -name '*.o' -o -name '*.hi' -delete` clears them.

**`renameFile … .o.tmp … does not exist` mid-boot, then `Failed, N modules added` and
hidden-package errors.** Two interpreters compiled into `live-odir` at once. The plugin
itself spawns the wrapper twice on every boot — the REPL plus a second instance it uses
to `:browse` for autocomplete — and after a source edit both would recompile the same
dirtied modules into the shared odir, racing each other's temp-file renames. The wrapper
now serialises this with a PID lock inside the odir: the first instance owns the object
cache, and a concurrent instance waits up to 30 s for the lock (the autocomplete browser
releases it within seconds); one still locked out after that (a reboot over a live
session) falls back to a plain bytecode GHCi, which writes nothing, and prints
`live ghci: object cache busy - bytecode session` to the console. Recover
from an already-poisoned odir with `rm -rf .stack-work/live-odir` (this clears the lock
too) and reboot — the next boot recompiles everything once.

**The controller is dead and nothing is wrong.** An orphaned ghci from a previous session
is still holding port 6010, so `cF` values never update and every knob reads its default.
`lsof -nP -iUDP:6010` names the process.

**A snippet prefix does not expand.** `~/.pulsar/snippets.cson` is a copy rather than a
symlink, and has drifted.

---

## Rebuilding on a fresh machine

Run the installer for the platform, `scripts/install-macos.sh` or
`scripts/install-linux.sh`, first with `--check`, which reports what it would do and
writes nothing. `--with-graph` adds Neo4j and the published corpus; `--no-build` skips
the build, the tests and the object cache. Pulsar must be closed: it rewrites its
settings on exit. The two scripts keep the same step numbers. Each first checks for what
it cannot install and names the command for anything missing, then does:

- the build (GHC 9.10.3 through ghcup, since `stack.yaml` sets `system-ghc: true`);
- a root `CLAUDE.md` that imports `.github/CLAUDE.md`, which a clone lacks because the
  root file is untracked;
- `live/system/SafeMIDIOut.sc` linked into `Platform.userExtensionDir`: a class, which
  SuperCollider compiles at start, and without which the startup file stops before
  `sc_ready`;
- `~/.pulsar/snippets.cson` linked to `live/system/pulsar/snippets.cson`: a copy drifts;
- the `tidalcycles` package and `atom-hydra`, their patches (`scripts/pulsar-apply-patches`:
  the console mirror, the event highlighting, and Hydra's), and the `ha-cues` package
  link;
- Pulsar's settings: the interpreter, and this machine's own path to
  `live/system/bin/ghci`;
- `livecode` on the PATH, and on macOS an `sclang` wrapper beside it, since the plugin
  starts `sclang` by name and the cask puts nothing on the PATH;
- the `-O2` object cache, warmed once so the first boot does not compile;
- with `--with-graph`, the composer graph (`docker compose up -d neo4j` and the
  `corpus-v3` dump). Only `seek` needs it; the library generates without.

Still done by hand:

- Homebrew and its casks (SuperCollider, Pulsar, Docker Desktop for the graph) on macOS,
  ghcup and stack;
- the SuperDirt and Dirt-Samples quarks, and flask for the monitor;
- the audio-device list (`wanted`) in `live/superdirt_startup.scd`, and the MIDI priority
  list (`~midiPriorities`) if the interface differs;
- the bindings of `live/system/pulsar/keymap.cson`: on Linux its `.platform-linux` block
  is copied into `~/.pulsar/keymap.cson` by hand, and on macOS the installer writes the
  file when there is none and otherwise leaves the bindings to be added;
- the camera grant for the terminal that runs `livecode`, for Hydra;
- `live/local`, a private clone of its own, and its `rig.hs` for this machine
  (`livecode jv`, `nano` or `symphonic` writes it).

Then `livecode`.

Sound check: [USER_GUIDE.md](../USER_GUIDE.md) §0 walks the three moving parts — MIDI
out, library in scope, graph reachable — in that order.
