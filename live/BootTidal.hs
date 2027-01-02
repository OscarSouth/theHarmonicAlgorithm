-- |
-- Minimal TidalCycles V3 BootTidal.hs for Harmonic Algorithm
--
-- This boot file provides:
--   1. Stream setup (d01-d16 MIDI, d1-d9 SuperDirt)
--   2. MIDI helpers (ch, cc, vel, ped)
--   3. Transport/timing (runSync, stopSync, bpm, setbpm)
--   4. Pattern utilities (oct, humanise, pullBy, pushBy)
--   5. Harmonic.Lib integration for Phase B/C/D types
--
-- NOT included (define per-performance in .tidal files):
--   - Scales (define in state.tidal)
--   - Instrument launchers pXX (define per-track)
--   - Legacy MusicData imports

:set -XOverloadedStrings
:set -XFlexibleContexts
:set prompt ""
:set prompt-cont ""
:set -Wno-operator-whitespace-ext-conflict
-- Warning classes that are idiom in a live session, not defects: rebinding a
-- name (start, k, s) is the central gesture, numeric literals default
-- constantly, a bare `d1 $ ...` is a discarded do-bind by design, and a
-- linear piece unpacks its sections with a list pattern. The
-- library itself still compiles under bare -Wall and stays clean; these apply
-- only to this boot file and to code evaluated at the prompt. Errors are
-- unaffected.
:set -Wno-name-shadowing
:set -Wno-type-defaults
:set -Wno-unused-do-bind
:set -Wno-unused-local-binds
:set -Wno-unused-matches
:set -Wno-x-partial
:set -Wno-incomplete-uni-patterns
import Sound.Tidal.Context hiding (defaultConfig)
import qualified Sound.Tidal.Config as TidalConfig
import Harmonic.Lib
import qualified Harmonic.Interface.Tidal.Orchestra as O
import qualified Sound.Osc.Fd as Osc
import qualified Sound.Osc.Transport.Fd.Udp as Osc
import Control.Concurrent (threadDelay, readMVar, forkIO, killThread, ThreadId, newMVar, swapMVar, modifyMVar_, newChan, readChan, writeChan)
import Control.Exception (SomeException, try, evaluate)
import qualified Data.Map as Map
import Sound.Tidal.ID (ID (..))

import System.IO (hSetEncoding, stdout, utf8)
hSetEncoding stdout utf8

-------------------------------------------------------------------------------
-- Stream Configuration (V3 with Link + Editor)
-------------------------------------------------------------------------------

let editorTarget = Target {oName = "editor", oAddress = "127.0.0.1", oPort = 6013, oLatency = 0.02, oSchedule = Pre BundleStamp, oWindow = Nothing, oHandshake = False, oBusPort = Nothing }
let editorShape = OSCContext "/editor/highlights"

tidal <- startStream (TidalConfig.defaultConfig {cFrameTimespan = 1/30, cEnableLink = False}) [(superdirtTarget {oLatency = 0.15}, [superdirtShape]), (editorTarget, [editorShape])]

-------------------------------------------------------------------------------
-- Core Stream Definitions
-------------------------------------------------------------------------------

-- `p` asks a pattern for what it is about to play before it sends it
-- (`unplayable`), as the clock will ask it, under any rehearsal transform in
-- force: one that cannot be played is refused here with its error, and its
-- stream keeps what it had. Tidal's own answer to an error met while it plays
-- is to step every stream back, the MIDI clock among them. Asking also has
-- each line prepare its voicings here, at the prompt, and not on the clock.
--
-- Every stream is then left with its last three patterns, as far back as a
-- transition reads. Tidal keeps every pattern a session has sent, with the
-- voicings each holds; the shortened lists are made here and now, since a
-- list left to be shortened later still holds all of it.
:{
p :: ID -> ControlPattern -> IO ()
p i pat = do
  now <- streamGetNow tidal
  gf  <- readMVar (sGlobalFMV tidal)
  refused <- unplayable now (gf pat)
  case refused of
    Just why -> putStrLn ("⚠ " ++ fromID i ++ " not sent: " ++ why)
    Nothing  -> do
      streamReplace tidal i pat
      modifyMVar_ (sPMapMV tidal) $ \streams ->
        let recent ps = let h = take 3 (psHistory ps) in length h `seq` ps { psHistory = h }
            trimmed   = fmap recent streams
        in foldr seq () trimmed `seq` pure trimmed
:}

-- A solo leaves the clock running: the streams that carry it (the MIDI clock,
-- the tempo, the 12 Step's display and the count-in) are soloed with any
-- stream, and released with the last.
:{
clockStreams :: [String]
clockStreams = ["transport", "t", "displayClock", "preroll"]

solo :: ID -> IO ()
solo i = mapM_ (streamSolo tidal) (i : map ID clockStreams)

unsolo :: ID -> IO ()
unsolo i = do
  streamUnsolo tidal i
  held <- Map.filterWithKey (\k ps -> psSolo ps && k `notElem` clockStreams) <$> readMVar (sPMapMV tidal)
  if Map.null held then mapM_ (streamUnsolo tidal . ID) clockStreams else pure ()
:}

:{
let list = streamList tidal
    mute = streamMute tidal
    unmute = streamUnmute tidal
    unmuteAll = streamUnmuteAll tidal
    unsoloAll = streamUnsoloAll tidal
    once = streamOnce tidal
    asap = once
    nudgeAll = streamNudgeAll tidal
    all = streamAll tidal
    resetCycles = streamResetCycles tidal
    setCycle = streamSetCycle tidal
    setcps = asap . cps
    -- Transitions
    xfade i = transition tidal True (Sound.Tidal.Transition.xfadeIn 4) i
    xfadeIn i t = transition tidal True (Sound.Tidal.Transition.xfadeIn t) i
    histpan i t = transition tidal True (Sound.Tidal.Transition.histpan t) i
    wait i t = transition tidal True (Sound.Tidal.Transition.wait t) i
    waitT i f t = transition tidal True (Sound.Tidal.Transition.waitT f t) i
    jump i = transition tidal True (Sound.Tidal.Transition.jump) i
    jumpIn i t = transition tidal True (Sound.Tidal.Transition.jumpIn t) i
    jumpIn' i t = transition tidal True (Sound.Tidal.Transition.jumpIn' t) i
    jumpMod i t = transition tidal True (Sound.Tidal.Transition.jumpMod t) i
    mortal i lifespan release = transition tidal True (Sound.Tidal.Transition.mortal lifespan release) i
    interpolate i = transition tidal True (Sound.Tidal.Transition.interpolate) i
    interpolateIn i t = transition tidal True (Sound.Tidal.Transition.interpolateIn t) i
    clutch i = transition tidal True (Sound.Tidal.Transition.clutch) i
    clutchIn i t = transition tidal True (Sound.Tidal.Transition.clutchIn t) i
    anticipate i = transition tidal True (Sound.Tidal.Transition.anticipate) i
    anticipateIn i t = transition tidal True (Sound.Tidal.Transition.anticipateIn t) i
    forId i t = transition tidal False (Sound.Tidal.Transition.mortalOverlay t) i
    -- SuperDirt streams: d1-d9 on orbits 101-109
    d1 = p 101
    d2 = p 102
    d3 = p 103
    d4 = p 104
    d5 = p 105
    d6 = p 106
    d7 = p 107
    d8 = p 108
    d9 = p 109
    -- MIDI streams: d01-d16 on channels 1-16
    d01 = p 1
    d02 = p 2
    d03 = p 3
    d04 = p 4
    d05 = p 5
    d06 = p 6
    d07 = p 7
    d08 = p 8
    d09 = p 9
    d10 = p 10
    d11 = p 11
    d12 = p 12
    d13 = p 13
    d14 = p 14
    d15 = p 15
    d16 = p 16
:}

-------------------------------------------------------------------------------
-- Launch / hush
--
-- `launch` silences every running stream except "transport", the MIDI clock
-- runSync owns, so a section commented out of a launcher always goes quiet;
-- it stops the info panel too, which a launcher's `,display order k` line
-- restarts. Sections take the shared family names (wind, brss, strg, perc, ctuo,
-- solo, tutti; tempo on "t"), so a launcher reads the same in every piece.
-------------------------------------------------------------------------------

-- The info panel's thread, and the bars `runSyncLoop` is repeating.
infoThread <- newMVar (Nothing :: Maybe ThreadId)
rehearsalLoop <- newMVar (Nothing :: Maybe (Time, Time))

-- The panel's posts go out from a thread of their own, one at a time in the
-- order they are made: a monitor that answers slowly holds up none of the cues
-- or pads, one that fails misses that bar only, and the blank panel `stopInfo`
-- posts lands after the last bar's.
panelPosts <- newChan :: IO (Control.Concurrent.Chan.Chan [String])
_ <- forkIO (let post = readChan panelPosts >>= postPanel >> post in post)

:{
stopInfo :: IO ()
stopInfo = do
  running <- swapMVar infoThread Nothing
  case running of
    Nothing -> pure ()
    Just t  -> killThread t >> writeChan panelPosts [] >> clearCues
:}

-- `info k`, started by a launcher's `,display order k`: the tidal-monitor
-- window shows four lines for each bar as it begins: the bar, tempo and the
-- form's levels; this bar's and the next bar's harmony (chord | pentatonic |
-- mode); and the sounding streams with their marks and direction. Muted
-- streams are left out, and a solo leaves only the soloed. Bars are four
-- cycles, and the panel starts at the count-in (cycle -4): earlier cycles are
-- the clock settling after runSync's reset, which takes effect on the next
-- frame. With no monitor listening the panel is left out without a word:
-- on macOS none runs, and the cues below do not depend on it.
--
-- The same thread sends the editor its cues (the ha-cues Pulsar package, UDP
-- 6014): the bar, the form row, the selected state, the order's words and the
-- sounding sections, checked every 20 ms and sent when they change. The MPC
-- Studio is sent the harmony in play for its pads the same way (see `pads`),
-- with the tempo and each layer's notes for a blend's steps, the kinetics
-- level for its lines' bands, and where the kinetics stand for its touch
-- strip's lights.
--
-- The panel and the cues clear when the piece is over: a silent bar, once a
-- stream has sounded, with nothing to come for a whole form loop, and for 32
-- bars at least, so a general pause, a section that enters late or a launcher
-- still sending its sections keeps them. They come back if a stream sounds
-- again.
:{
info :: IK -> IO ()
info k = do
  stopInfo
  t <- forkIO (threadDelay 100000 >> go False Nothing [] Nothing Nothing Nothing Nothing False)
  _ <- swapMVar infoThread (Just t)
  pure ()
  where
    ahead = max 32 (ceiling (kLoopCycles (fst k) / 4)) :: Int
    go heard shown sections sent lit lev bar9 over = do
      now <- streamGetNow tidal
      let bar = 4 * fromIntegral (floor (now / 4) :: Int)
      if now < -4 then threadDelay 20000 >> go heard shown sections sent lit lev bar9 over else do
        gf <- readMVar (sGlobalFMV tidal)
        st <- readMVar (sStateMV tidal)
        (heard', sections', over') <- if Just bar == shown then pure (heard, sections, over) else do
          pmap <- readMVar (sPMapMV tidal)
          cps  <- streamGetCPS tidal
          lp   <- readMVar rehearsalLoop
          let soloing = any psSolo (Map.elems pmap)
              streams = [ (name, psPattern ps) | (name, ps) <- Map.toList pmap
                        , not (psMute ps), not soloing || psSolo ps ]
              ls = infoLines k gf lp streams st (realToFrac cps) bar
              silent c = null (soundingStreams gf st streams c)
              done = heard && bar >= 0 && silent bar && (over || and (map silent (take ahead (iterate (+ 4) (bar + 4)))))
          d <- try (evaluate done)
          if either (const False) id (d :: Either SomeException Bool)
            then (if over then pure () else writeChan panelPosts [] >> clearCues) >> pure (heard, [], True)
            else do
              r <- try (evaluate (length (concat ls)))
              writeChan panelPosts (either (\e -> ["info: " ++ takeWhile (/= '\n') (show (e :: SomeException))]) (const ls) r)
              ss <- try (evaluate (let xs = soundingStreams gf st streams bar in length (concat xs) `seq` xs))
              let ss' = either (const []) id (ss :: Either SomeException [String])
              pure (heard || not (null ss'), ss', False)
        c <- try (evaluate (let x = cuesAt k gf st sections' now in length (show x) `seq` x))
        sent' <- case c :: Either SomeException Cues of
          _ | over'                      -> pure Nothing
          Right cues | Just cues /= sent -> sendCues cues >> pure (Just cues)
          _                              -> pure sent
        tempo' <- streamGetCPS tidal
        let cpsNow = fromIntegral (round (realToFrac tempo' * 1000 :: Double) :: Int) / 1000 :: Double
        h <- try (evaluate (let x = (\l (pcx, i) -> (padHarmony l, cpsNow, padLayers pcx i)) <$> layersAt k gf st now <*> barAt k gf st now in length (show x) `seq` x))
        lit' <- case h :: Either SomeException (Maybe (PadHarmony, Double, [[Int]])) of
          Right (Just x@(ph, c', ls')) | Just x /= lit -> sendHarmonyWith ph c' ls' >> pure (Just x)
          _                                            -> pure lit
        v <- try (evaluate (let x = (\y -> round (y * 200) :: Int) <$> signalAt k gf st now in length (show x) `seq` x))
        lev' <- case v :: Either SomeException (Maybe Int) of
          Right (Just x) | Just x /= lev -> sendKinetics (fromIntegral x / 200) >> pure (Just x)
          _                              -> pure lev
        q <- try (evaluate (let x = stripSegment <$> kineticsAt k gf st now in length (show x) `seq` x))
        bar9' <- case q :: Either SomeException (Maybe (Int, Int)) of
          Right (Just x) | Just x /= bar9 -> sendStrip x >> pure (Just x)
          _                               -> pure bar9
        threadDelay 20000
        go heard' (Just bar) sections' sent' lit' lev' bar9' over'
:}

-- `follow`, a launcher entry after `display`: the editor's score and surface
-- panes keep to the line in play (the ha-cues package, through `followCues`).
-- `launch` switches it off, so a launcher without the entry leaves the panes alone.
:{
follow :: IO ()
follow = followCues True
:}

:{
launch :: IO ()
launch = do
  stopInfo
  followCues False
  playing <- Map.keys <$> readMVar (sPMapMV tidal)
  mapM_ (\k -> p (ID k) silence) (filter (/= "transport") playing)
:}

-------------------------------------------------------------------------------
-- MIDI Helpers
-------------------------------------------------------------------------------

midi = s "thru"
ccScale = fmap ccLevel
cc n val = control (ccScale val) #io n where io n = (midicmd "control" #ctlNum n)
cc' c n val = control (ccScale val) #io n c where io n c = (midi #midicmd "control" #midichan (c-1) #ctlNum (n))
setCC c n val = once $ control (val) #io n c where io n c = (midi #midicmd "control" #midichan (c-1) #ctlNum (n))
ped = cc 64

-- Runs a line of SuperCollider through the /run-code backdoor that
-- superdirt_startup.scd opens on 57121.
:{
scRun :: String -> IO ()
scRun code = Osc.withTransport (Osc.openUdp "127.0.0.1" 57121) $ \u ->
  Osc.sendMessage u (Osc.message "/run-code" [Osc.string code])
:}

-- Holds a port back by a time in seconds: `portLag 1 0.015` plays the first
-- port 15 ms late, to meet synths heard through audio buffers on the second.
-- For finding the lag by ear; a machine keeps it in live/local/ports.scd.
:{
portLag :: Int -> Double -> IO ()
portLag port secs = scRun ("~portLag.(" ++ show port ++ ", " ++ show (max 0 secs) ++ ")")
:}

-------------------------------------------------------------------------------
-- Rig
--
-- One orchestral module answers on the port. Declare it here and every
-- instrument name below resolves to its channel map, so performance files and
-- snippets never name a channel. The default is the JV-1010; a machine with
-- another module keeps a one-line `live/local/rig.hs` (`rig = nanoSynth`),
-- which is gitignored and read here when present. The path is relative to the
-- repository root, the directory the interpreter starts in.
-- The names are bound from the qualified module so the binding is not
-- self-referential.
-------------------------------------------------------------------------------

rig = jv1010

:{
:def localRig \_ -> let f = "live/local/rig.hs" in
  System.IO.Error.catchIOError (readFile f >>= \src -> length src `seq` pure (":script " ++ f)) (\_ -> pure "")
:}
:localRig

:{
flute      = O.flute rig
piccolo    = O.piccolo rig
oboe       = O.oboe rig
clarinet   = O.clarinet rig
bassoon    = O.bassoon rig
horn       = O.horn rig
trombone   = O.trombone rig
basstrom   = O.basstrom rig
harp       = O.harp rig
timpani    = O.timpani rig
violin1    = O.violin1 rig
violin2    = O.violin2 rig
viola      = O.viola rig
cello      = O.cello rig
contrabass = O.contrabass rig
harpsichord = O.harpsichord rig
-- score mode: the same instruments as `flute' "p" pitches` (Harmonic.Interface.Tidal.Score)
flute'      = O.flute' rig
piccolo'    = O.piccolo' rig
oboe'       = O.oboe' rig
clarinet'   = O.clarinet' rig
bassoon'    = O.bassoon' rig
horn'       = O.horn' rig
trombone'   = O.trombone' rig
basstrom'   = O.basstrom' rig
harp'       = O.harp' rig
timpani'    = O.timpani' rig
violin1'    = O.violin1' rig
violin2'    = O.violin2' rig
viola'      = O.viola' rig
cello'      = O.cello' rig
contrabass' = O.contrabass' rig
harpsichord' = O.harpsichord' rig
bassdrum   = O.bassdrum rig
tamtam     = O.tamtam rig
tambourine = O.tambourine rig
triangle   = O.triangle rig
woodblock  = O.woodblock rig
crashcymbal = O.crashcymbal rig
ridecymbal  = O.ridecymbal rig
chimes      = O.chimes rig
snaredrum   = O.snaredrum rig
pizz       = O.pizz rig
spicc      = O.spicc rig
marc       = O.marc rig
legg       = O.legg rig
arco       = O.arco rig
:}

-- Cold configuration of the declared module: each one-shot fires, then a
-- tenth of a second passes before the next so the module never queues. Run
-- once after power-up. A rig whose patches live on the device sends nothing.
:{
setupRig :: IO ()
setupRig = mapM_ (\pat -> once pat >> threadDelay 100000) (rigSetup rig)
:}

-- The MPC Studio's pads as a pitch matrix on the rig's instruments:
-- `pads "harp"` for one, `pads unisono` for a blend of several (`blend`,
-- `line`), or `padsCh 6` for a channel by number, `padsCh 0` for off. The
-- pads start in the register of the instrument named, or of a blend's first
-- line, with the bank buttons on four octaves across its range (D lowest); a
-- numbered channel's start on C3. The pads play the mode in force and are lit
-- by the harmony while a launcher's `display` runs; without one they play C
-- major, and a blend's lines all sound whatever their bands.
:{
pads :: PadBlend -> IO ()
pads (PadBlend ls) = case [ plName l | l <- ls, O.rigChannel rig (plName l) == Nothing || O.instrumentRange (plName l) == Nothing ] of
  (name : _) -> putStrLn ("pads: no \"" ++ name ++ "\" on this rig. One of: " ++ unwords (map fst (O.rigChannels rig)))
  [] -> case [ (c, r, l) | l <- ls, Just c <- [O.rigChannel rig (plName l)], Just r <- [O.instrumentRange (plName l)] ] of
    []                      -> padsCh 0
    rs@((_, r, l) : _)      -> sendBlend (padPlace r (plOctave l)) rs
:}

-------------------------------------------------------------------------------
-- Continuo voice — the plucked/keyboard colour, on the rig's continuo channel
--
-- The orchestra is a fixed, deliberate configuration. The one permitted
-- variation is the continuo voice (ch 7 on every rig), which may be sounded as any
-- pitched polyphonic plucked / keyboard / mallet / choral colour.
--
-- Set ONCE per movement, in the launcher's mapM_ list — never hot-swapped
-- mid-flow. `setContinuo` is IO (), so it sits alongside `launch` and `setbpm`:
--
--   mapM_ id [launch, setbpm tempo
--     , setContinuo harpsichordV        -- Baroque continuo
--     , strg f k  $ d 0.8
--     ]
--
-- The JV-1010 selects a patch with Bank Select (CC0 msb / CC32 lsb) followed
-- by a Program Change, so a continuo voice carries its full bank address. Quote
-- Orchestral-card numbers straight off Roland's 001-255 listing via `orch`;
-- reach the internal sets with `presetA` / `presetB`.
-------------------------------------------------------------------------------

-- Bank select (msb, lsb) + program change on one channel; fires once.
:{
progSel :: Int -> Int -> Int -> Int -> IO ()
progSel c msb lsb pc = mapM_ id
  [ setCC (fromIntegral c) 0  (fromIntegral msb)
  , setCC (fromIntegral c) 32 (fromIntegral lsb)
  , once $ midicmd "program" #progNum (fromIntegral pc) #ch (fromIntegral c)
  ]
:}

-- Bank addressing and the named continuo voices (`orch`, `presetA`/`presetB`,
-- harpV, harpsichordV, organV ...) live in
-- Harmonic.Interface.Tidal.Devices.JV1010.
:{
setContinuo :: ContinuoVoice -> IO ()
setContinuo (msb, lsb, pc) = progSel (rigContinuo rig) msb lsb pc
:}

-- Both ports: channels 17 to 32 are the second (a machine with one hears them twice).
allNotesOff = setCC (stack (map pure [1 .. 32])) "[123,64]" 0
subPedalOff = setCC "10" "64" 0
hmnxPedalOff = setCC "11" "64" 0
-- The kick's lamp (CC 32 on the MPC's channel) is lit and put out by the
-- pattern that plays the kick; silencing that pattern between the two leaves
-- it lit.
kickLampOff = setCC "10" "32" 0
launch' = launch >> subPedalOff >> hmnxPedalOff
hush = launch >> subPedalOff >> hmnxPedalOff >> kickLampOff >> allNotesOff
launch'' = hush
-- `hush'` silences every stream, the MIDI clock with them, so it sends Stop:
-- the hardware is not left running on a clock that has gone. The streams are
-- silenced before anything else is done: the notes-off follow, so nothing
-- sounds again behind them, and the panel is closed last.
hush' = streamHush tidal >> (once $ midicmd "stop" # midi) >> subPedalOff >> hmnxPedalOff >> kickLampOff >> stopInfo
panic = hush' >> allNotesOff
hush'' = panic

-------------------------------------------------------------------------------
-- Pattern Helpers
-------------------------------------------------------------------------------

lfo wave lo hi = segment 16 $ range lo hi wave
(|=) = (#)


-------------------------------------------------------------------------------
-- Transport / Timing
-------------------------------------------------------------------------------

bpm t = cps (t/60)
-- The tempo is one stream, "t", in every piece: Tidal sets the clock at each
-- onset that carries `cps`. `setbpm` holds one tempo from bar 1, with bar 0,
-- the count-in, at half of it; `tempi` takes score blocks for a piece whose
-- tempo changes (`tempi [bars 0 0 $ bpm 37, bars 1 13 $ bpm 74, bars 14 16 $
-- bpm 75]`), its bar 0 as written. `hush` stops "t" and the clock keeps its
-- last value.
setbpm tempo = p "t" $ stack [filterWhen (< 0) $ bpm (tempo / 2), filterWhen (>= 0) $ bpm tempo]
tempi blocks = p "t" $ score blocks

-- runSync opens the session on bar 0: the cycle count is set to -4, so bar 0
-- is the four beats before cycle 0 and bar 1 begins at cycle 0, where `rh 1`
-- and `bars 1` sit. MIDI clock (24 ticks a beat) runs from bar 0, so every
-- receiver has locked before Start: the X3 re-clocker fits over 96 ticks, one
-- bar. Start is sent once, half a tick before cycle 0, so the tick it precedes
-- is beat 1. Bar 0 plays at half `tempo`, a count-in two bars of the pulse
-- long, and bar 1 at `tempo`: runSync sets both through `setbpm`, which a
-- launcher's own `setbpm` or `tempi` then replaces. "transport" is not
-- silenced by `launch`: `hush` and a re-run launcher leave the clock running;
-- stopSync sends Stop and ends it, and so do `hush'` and `panic`, which
-- silence everything.
--
-- A running clock is stopped before the jump to bar 0, so a re-run starts the
-- hardware from the top as the first run does. The gap is six ticks at the
-- outgoing tempo, plus a frame: the X3 restarts its re-clocker after four
-- missing ticks. Ticks already scheduled (process-ahead) play out first; the
-- new ones are scheduled the same distance ahead, so the gap is the wait.
--
-- The rehearsal forms re-time every stream at once through Tidal's global
-- transform (`all`), keeping bar 0 as written and putting a chosen bar at
-- cycle 0 (Score: fromBar, betweenBars, loopBars):
--   runSyncFrom 17 tempo        bar 17 onward
--   runSyncBetween 17 20 tempo  bars 17-20 once, then silence (clock included)
--   runSyncLoop 17 20 tempo     bars 17-20 repeated
-- Sections re-sent while one runs stay in it. Each runSync form replaces any
-- `all` transform set by hand, and stopSync clears it. The hardware still
-- counts Start as its bar 1: song position is not sent.
--
-- `runWith tempo` in a launcher's runSync line changes nothing: the clock, the
-- position and any rehearsal form stay as they are, and the launcher's
-- sections are re-sent in place.
:{
runSyncWith :: (ControlPattern -> ControlPattern) -> Double -> IO ()
runSyncWith warp tempo = do
  _ <- swapMVar rehearsalLoop Nothing
  hush
  once $ midicmd "stop" # midi
  p "transport" silence
  cpsOut <- streamGetCPS tidal
  threadDelay $ round ((1/30 + 0.25 / cpsOut) * 1000000)
  setcps (pure (tempo / 120))
  setbpm (pure tempo)
  all warp
  setCycle (-4)
  p "transport" $ stack [midicmd "midiClock*24", (1/48) <~ playFor 0 1 (midicmd "start")] # midi
  putStrLn $ "SYNC · " ++ show tempo ++ " bpm · bar 0 now at half tempo, Start on bar 1"

runSync :: Double -> IO ()
runSync = runSyncWith id

runSyncFrom :: Time -> Double -> IO ()
runSyncFrom a = runSyncWith (fromBar a)

runSyncBetween :: Time -> Time -> Double -> IO ()
runSyncBetween a b = runSyncWith (betweenBars a b)

runSyncLoop :: Time -> Time -> Double -> IO ()
runSyncLoop a b tempo = do
  runSyncWith (loopBars a b) tempo
  _ <- swapMVar rehearsalLoop (Just (a, b))
  pure ()

runWith :: Double -> IO ()
runWith _ = putStrLn "SYNC · running on, sections re-sent in place"

stopSync :: IO ()
stopSync = do
  stopInfo
  once $ midicmd "stop" # midi
  p "transport" silence
  all id
  putStrLn "SYNC STOP"
:}

-- A linear piece is written once, top to bottom in bar order, as a function
-- of k; `section` gives each of its sections a launcher function shaped like
-- a kinetic section (f k d), on the section's own stream. One equation
-- unpacks them, the piece in its `where`:
--
--   [wind, brss, strg] = section andante <$> ["wind", "brss", "strg"]
--     where
--     andante k = score [...]
--
-- Orchestral instruments play in their family's section ("wind", "brss",
-- "perc", "strg"); `staff "name" $ …` labels any other line; "tutti" is the
-- whole piece.
:{
section :: (IK -> ControlPattern) -> String -> (ControlPattern -> ControlPattern) -> IK -> Pattern Double -> IO ()
section piece name f k d = p (ID name) $ f (only name (piece k)) |* vel d
:}
steptrig pat = mono $ midinote (toScale [-1, 0, 2, 4, 5, 7, 9, 10] $ (((pat-1) `mod` 8)+1)) |= vel 1 #ch 5

-------------------------------------------------------------------------------
-- Harmonic Algorithm Integration
--
-- Import Harmonic.Lib for access to:
--   * Progression type (Phase B)
--   * rotate, excerpt, insert, switch, clone, extract (Arranger)
--   * transposeP, reverseP, fuse, expandP (Arranger)
--   * progOverlap, progOverlapF, progOverlapB (Arranger)
--   * grid, flow, lite, literal, root (Voicing paradigms; grid/flow via cyclic DP)
--   * arrange, applyProg, voiceRange (Pattern application)
--   * overlapF (Pattern sustain/legato)
--   * PitchClass, NoteName, Chord, Cadence, CadenceState (Core types)
--   * initCadenceState, fromCadenceStates (Construction)
--   * gen and its families with their modifiers (Phase C database generation)
--   * HarmonicContext (R constraints); Layer selectors T/S/M + TS/TM/SM/TSM/PT
--
-- Voicing paradigms:
--   * grid: Cyclic DP, root always in bass, smooth compact voice leading
--   * flow: Cyclic DP, any inversion allowed for smoothest motion
--   * lite/literal: Literal intervals, no voice leading applied
--   * root: bass pitch class per bar (bass-line extraction; no DP)
--   * fund: harmonic fundamental per bar, inversion-invariant (sub/kick)
--   (>=6-PC bars auto-route to strataModeFlow's bar-0 lattice semantics)
--
-- All types are Phase B (MusicData has been deprecated).
-------------------------------------------------------------------------------

-- Where the piece is: the 12 Step's LED feed (the CC arithmetic lives in
-- Harmonic.Interface.Tidal.Display) and the bar panel with the editor's cues
-- (`info`), both reading k as played through `assembleK order k`. `order` is
-- a score piece's `assemble` order, "" for a piece played as written.
-- One line in the launcher's mapM_ list:  ,display order k   or   ,display "" k
--   display  — counter cells show the current BAR NUMBER in the form loop
--   display' — counter cells show elapsed SECONDS instead
-- (time-unit doctrine: unprimed = bars, primed = seconds — as mark / mark')
display  order k = let k' = assembleK order k in p "displayClock" (displayClock  k') >> info k'
display' order k = let k' = assembleK order k in p "displayClock" (displayClock' k') >> info k'

-- Harmonic state for the X3 note-mapper: the layer's pitch classes held as
-- MIDI 108-119 on ch 10 (Harmonic.Interface.Tidal.Bridge.harmonicState).
-- Launcher line:  ,kmap f k T     (T | S | M | TS | TM | SM | TSM | PT)
kmap f k lyr = p "kmap" $ f $ harmonicState lyr k

-- The JV-1010 drum map (kick, snap, hhcl/hhop, ride, crash, snare, hh ...)
-- lives in Harmonic.Interface.Tidal.Devices.JV1010.

-------------------------------------------------------------------------------
-- Studio rig
--
-- The studio rig's channel map, one owner per channel and the device side of
-- it, is written once, in Harmonic.Interface.Tidal.Instruments. The orchestra
-- is a separate rig with its own map (the `rig` declared above).
--
-- The AIRA program — four performable layers, one Pulsar snippet each:
-- s101 (S-1 synth voice), smpl (P-6 pads, 48 one-shots at fixed pitch),
-- auto (P-6 focused pad, played chromatically), gnlr (P-6 granular engine).
-- The P-6's three channels are received independently, so smpl/auto/gnlr
-- sound together and share only the unit's voice pool.
--
-- The P-6 has ONE control-change set, received on either its granular or its
-- auto channel, so every p6 control serves both layers. Each defaults to the
-- granular channel; postfix a channel to retarget it, since # takes values
-- from the right:
--
--   , p6cutoff (lfo saw 0.2 0.9) # ch 16     -- the same control, on auto
--
-- Maps and composite controls live in Harmonic.Interface.Tidal.Devices.S1
-- and .P6.
-------------------------------------------------------------------------------

-------------------------------------------------------------------------------
-- Rhythm library and pattern helpers
--
-- The clave/cascara grids (`son32`, `rumba32`, `bossa32`, `bellpat32` and
-- their 2-3 rotations) live in Harmonic.Interface.Tidal.Groove; `swing8` /
-- `swing16`, `over` / `-->` and `binaryrange` live in
-- Harmonic.Interface.Tidal.Utils.
-------------------------------------------------------------------------------

-------------------------------------------------------------------------------
-- Motivic development
--
-- Motifs are plain patterns: a `Pattern Bool` rhythm, a `Pattern Int` contour
-- (voicing-index degrees — realised against the active harmony by `arrange`).
-- The classic developments are just Tidal:
--   retrograde  = rev        augmentation = slow n      transposition = |+ / |-
--   diminution  = fast n     rotation     = <~ / ~>     combination   = struct
-- The operators that fill the gaps — `>:<`, `mirror`, `retro`, `retroN` —
-- live in Harmonic.Interface.Tidal.Motif.
-------------------------------------------------------------------------------

-- Preloaded motif slots (rhythm / contour / motif, with ' and '' tiers).
-- Each tuple binds all three in one statement (motif = rhythm >:< contour).
-- Arrangement files override the non-primed trio; unset tiers fall back here.
-- Default is a neutral root pulse (rhythm ungated, contour = root).
(rhythm  , contour  , motif  ) = ("1/4", "0/4", rhythm   >:< contour  ) :: (Pattern Bool, Pattern Int, Pattern Int)
(rhythm' , contour' , motif' ) = ("1/4", "0/4", rhythm'  >:< contour' ) :: (Pattern Bool, Pattern Int, Pattern Int)
(rhythm'', contour'', motif'') = ("1/4", "0/4", rhythm'' >:< contour'') :: (Pattern Bool, Pattern Int, Pattern Int)

-------------------------------------------------------------------------------
-- Performance Utilities (count, metronome, preroll)
-------------------------------------------------------------------------------

-- metronome: `ks` clicks a bar, the downbeat accented. preroll: the same click
-- as a count-in on bar 0 only (see runSync) — every 1/ks bar through the first
-- half, every 1/(2 ks) through the third quarter, the last quarter silent. At
-- ks 4 that is "[x ~ x ~ x x ~ ~]"; bar 0 plays at half tempo (runSync), so it
-- counts in two bars of the pulse.
:{
clicks pat d = click pat |= vel "[1 0.2@126]/4" |* vel d
metronome ks d = p "click" $ clicks (slow 4 $ fast ks "1") d
preroll ks d = p "preroll" $ playFor (-4) 0 $ clicks (slow 4 $ stack [mask "1 0" (fast ks "1"), mask "0 0 1 0" (fast (2*ks) "1")]) d
:}

-- One count pad per chord, held until the next chord's pad takes over (legato 1:
-- the note-off lands on the chord boundary), so the lit pad names the chord in
-- play. The pads are one-shots: each sample plays out regardless of the hold.
-- There are eight pads, MIDI 25 to 32: a chord past the eighth lights the
-- eighth, so no selection reaches the kick below the pads or the notes above.
count k d = p "count" $ midinote (fromIntegral . (+ 24) . max 1 . min 8 <$> snd k) # ch 10 # legato 1 |* vel d

-------------------------------------------------------------------------------
-- Q-Link Controller Bridge (CC 100-110 via qlink-bridge.scd → OSC port 6010)
-------------------------------------------------------------------------------

qlink1 = cF 0 "100"
qlink2 = cF 0 "101"
qlink3 = cF 0 "102"
qlink4 = cF 0 "103"

tgl1 = cF 0 "104"
tgl2 = cF 0 "105"
tgl3 = cF 0 "106"
tgl4 = cF 0 "107"
tgl5 = cF 0 "108"

xyX = cF 0 "109"
xyY = cF 0 "110"

exP = cF 0 "111"
-- The MPC Studio's touch strip, 0 at the bottom to 1 at the top; it holds
-- where the finger left it.  k = lK strip strip s r
strip = cF 0 "strip"

-- Blanks the SuperDirt console panel.
sdc = scRun "~consoleClear.value"

:{
let setI = streamSetI tidal
    setF = streamSetF tidal
    setS = streamSetS tidal
    setB = streamSetB tidal
:}

(o1,o2,o3) = (o,o,o) where o = slow 16 $ lfo tri 0 1
(q1,q2,q3,p4) = (qlink1, qlink2, qlink3, qlink4)
-- The MPC Studio's button rows as whole numbers: ten is 0-9, eight is 0-7
-- (ten + 1 counts 1-10). Doubled to 1, a row stays on its last number.
ten   = over qlink3 [0 .. 9]
eight = over qlink4 [0 .. 7]
(t1,t2,t3,t4,t5) = (tgl1, tgl2, tgl3, tgl4, tgl5)

-- The banner is the boot's last line: `:script` stops at the first error, so
-- seeing it means every line above loaded.
putStrLn $ "theHarmonicAlgorithm V3 boot complete. rig: " ++ rigName rig

-------------------------------------------------------------------------------
-- End BootTidal.hs
-------------------------------------------------------------------------------
