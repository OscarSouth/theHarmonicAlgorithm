-- |
-- Module      : Harmonic.Interface.Tidal.Groove
-- Description : Rhythm section interface for sub-bass and kick patterns
--
-- Provides 'subKick' (sub-bass and kick, held by note duration) and 'fund'
-- (fundamental bass note extraction) for rhythm-section integration
-- with harmonically-generated progressions.
--
-- 'subKick' tracks the harmony: it reads the fundamental of whichever bar the
-- form is currently on, so the sub follows a modulation without being
-- rewritten. In a launcher it is an ordinary block:
--
-- @
-- subk f k d = p \"subk\" $ f
--   $ subKick d k fund (1\/2, \"1 ~ ~ ~\", \"~\", \"~ ~ 1 ~\")
-- @
--
-- (dynamics, context, voice strategy, then (maxDur, sub-on, manual-off,
-- kick) pattern strings). @subKick'@ takes a list in each of those four
-- slots and walks every list across the kinetics range on its own grid, so
-- the sub grows and relaxes with the form. Dynamics discipline: the launcher @d@ is the
-- only dynamic applied — 'subKick' deliberately ignores the form's
-- 'kDynamic' envelope, so the sub holds its level while the orchestra
-- swells and ducks around it.
--
-- Each sub note rings from its onset to the next kill boundary by its own note
-- length ('holdToNext' + @legato 1@) — see 'subKick' for why the hold is by
-- duration and not by a CC64 pedal.

module Harmonic.Interface.Tidal.Groove
  ( fund
  , subKick
  , subKick'
  , holdToNext
  , noteoff
    -- * Clave and cascara grids
  , son32, son23, rumba32, rumba23, bossa32, bossa23, bellpat32, bellpat23
  ) where

import qualified Harmonic.Rules.Import.Jazz as J
import qualified Harmonic.Rules.Types.Harmony as H
import qualified Harmonic.Rules.Types.Progression as P
import qualified Harmonic.Rules.Types.ProgressionContext as PC
import Harmonic.Interface.Tidal.Form (Kinetics(..), IK, ki, kinPick)
import Data.List (nub, sortOn)
import Data.Maybe (catMaybes, mapMaybe)
import Data.Foldable (toList)
import Sound.Tidal.Context

-- | Extract harmonic roots regardless of inversion — the harmonic
-- FUNDAMENTAL uniformly, where 'Harmonic.Interface.Tidal.Arranger.root'
-- is uniformly the sounding bass. Triads go through inversion detection
-- (a first-inversion bar reports its harmonic root, not its bass). Bars
-- of more than three tones, and triads that carry a jazz name, ask the
-- jazz namer for the rotation: a slash structure (Bb7 over Ab) reports its
-- true root (Bb), matching the chart-convention grid name; a root-position
-- extended chord, a jazz @m+@ (a minor triad with a raised fifth, not a
-- major triad over its third) and any set the namer cannot read keep
-- their stored anchor. The walking bass
-- reads a voice function only for beat-1 pitch choice; its classical and
-- strata walks price the rest of the bar from this same root.
fund :: P.Progression -> [[Int]]
fund prog =
  let cadenceStates = toList (P.unProgression prog)
  in map fundToInt cadenceStates
  where
    fundToInt :: H.CadenceState -> [Int]
    fundToInt cs = [J.soundingRoot cs]

-- | Truncate each gate onset's note length to at most @1\/n@ of a bar (bar = 4
--   cycles), else extend it to the next onset. Only @True@ onsets sound; a
--   truncated tail is a rest; onsets are not moved. Pair with @# legato 1@ on
--   sustaining instruments to hear the length. Precondition: @n > 0@.
--
--   Bar patterns are written @\"\/4\"@ (1 cycle = 1 beat, 1 bar = 4 cycles), so
--   e.g. @noteoff 4@ caps each hit at a quarter note (1 cycle):
--
--   > noteoff 4 "[[1 0 0 0] [0 0 0 0] [1 0 0 0] [1 0 0 0]]\/4"  ==  "[1 0 1 1]\/4"
noteoff :: Time -> Pattern Bool -> Pattern Bool
noteoff nBeats p = splitQueries $ p { query = f, steps = Nothing, pureValue = Nothing }
  where
    barLen = 4
    cap    = barLen / nBeats
    f st =
      let a   = arc st
          b0  = barLen * sam (start a / barLen)          -- enclosing-bar start
          ons = sortOn (start . wholeOrPart)
                  $ filter (\e -> eventHasOnset e && value e)
                  $ query p st { arc = Arc b0 (b0 + barLen) }
          nexts = drop 1 (map (start . wholeOrPart) ons) ++ [b0 + barLen]
          build ev nx =
            let s0 = start (wholeOrPart ev)
                w  = Arc s0 (min nx (s0 + cap))
            in (\pt -> ev { whole = Just w, part = pt }) <$> subArc a w
      in catMaybes (zipWith build ons nexts)

-- | Normalize pitch classes to the MPC sub program's octave, MIDI 12–23
-- (C-1–B-1 in MPC notation). The lane sits below every orchestral module's
-- kit on channel 10, so one MPC layout serves both rigs.
-- Empty list returns 11 (B-2, where no sample is assigned = silence).
normalizeToSubRange :: [Int] -> Int
normalizeToSubRange [] = 11  -- B-2: no sample (silence)
normalizeToSubRange (pc:_) = 12 + (pc `mod` 12)

-- | Where a rest of a pattern begins: an onset wherever one of its events
-- ends and no other follows on.
restOnsets :: Pattern a -> Pattern Bool
restOnsets pat = Pattern q Nothing Nothing
  where
    reach = 1 / 1048576
    q st =
      let Arc a b = arc st
          ends    = nub [ t | e <- query pat st { arc = Arc (a - reach) b }, Just w <- [whole e]
                            , let t = stop w, t >= a, t < b ]
      in [ Event (Context []) (Just (Arc t (t + reach))) (Arc t (min b (t + reach))) True
         | t <- ends, null (query pat st { arc = Arc t (t + reach) }) ]

-- | Hold each onset of @pat@ for its own length, rewriting the event whole
-- to @[onset, end)@ (continuation fragments across cycles are preserved). A
-- note ends at the first boundary in @bounds@ after its onset (a boundary is
-- where a sounding note must stop), or after the length @caps@ holds at its
-- onset if that comes sooner, and never later than @look@ cycles on. Each
-- note's end is its own: a boundary or a cap that belongs to another note
-- cannot shorten it or let it run on. Pair with @# legato 1@ so the emitted
-- MIDI note-off lands on the end. Values are sampled once at the onset and
-- held for the whole note (no mid-note re-sampling). @look@ is also the
-- lookback: a note longer than it would be forgotten while it sounds.
holdToNext :: Time -> Pattern Bool -> Pattern Time -> Pattern a -> Pattern a
holdToNext look bounds caps pat =
  splitQueries $ pat { query = f, steps = Nothing, pureValue = Nothing }
  where
    f st =
      let a    = arc st
          c0   = sam (start a)
          -- Onsets from up to `look` cycles back may still be sounding now.
          ons  = filter eventHasOnset
                   $ query pat st { arc = Arc (c0 - look) (c0 + 1) }
          bnds = sortOn id
                   $ map (start . wholeOrPart)
                   $ filter (\e -> eventHasOnset e && value e)
                   $ query bounds st { arc = Arc (c0 - look) (c0 + look + 1) }
          -- The cap in force at the onset; none, or one that is no length
          -- at all, leaves the note to its boundaries.
          capAt s0 = case sortOn (start . part) (query caps st { arc = Arc s0 (s0 + instant) }) of
                       (e : _) | value e > 0 -> min look (value e)
                       _                     -> look
          build ev =
            let s0 = start (wholeOrPart ev)
                w  = Arc s0 (minimum ((s0 + capAt s0) : take 1 (filter (> s0) bnds)))
            in (\pt -> ev { whole = Just w, part = pt }) <$> subArc a w
      in mapMaybe build ons
    instant = 1 / 1048576

-- | Groove interface: kick and sub bass locked to the harmony, with chord
-- selection and kinetics gating from 'IK'.
--
-- Sub on\/off patterns and the kick pattern are bar-relative:
-- @\"[1]\/2\"@ = one onset every 2 bars, @\"1*4\"@ = 4 kicks per bar.
--
-- Each sub note is held by its own duration, and the sub is one voice: a
-- note ends at the first of the next manual off (@subOffPat@), the next sub
-- note, and — for @maxDur < 1@ — its own onset plus @maxDur@ of a bar. At
-- @maxDur >= 1@ it is held until one of the first two, and for two bars at
-- most (@subLook@): onsets further apart than that leave silence between. It
-- is emitted with @legato 1@ so the note-off lands on that end. One note's
-- length never decides another's: a shared set of ends would let an early
-- note's off fall inside a later note, and on a repeated pitch that off
-- silences the note just struck. The hold is by note length, not by a CC64
-- pedal: the MPC sub program does not treat CC64 as a damper (a MIDI
-- note-off arriving under a held pedal is stranded), so no CC64 is emitted
-- here at all.
--
-- Chord selection uses 'innerJoin' — we WANT new note-ons when the chord
-- changes. Sub is gated at @(0.1, 1)@ and kick at @(0.2, 1)@ via 'ki'. The
-- launcher dynamic is the only dynamic applied — 'subKick' deliberately
-- ignores the form's 'kDynamic' envelope, so the sub holds its level while the
-- orchestra swells and ducks around it.
subKick :: Pattern Double
         -> IK
         -> (P.Progression -> [[Int]])
         -> (Time, String, String, String)
         -> Pattern ValueMap
subKick dyn k voiceFunc (maxDur, subOnStr, subOffStr, kickStr) =
  subKick' dyn k voiceFunc ([maxDur], [subOnStr], [subOffStr], [kickStr])

-- | 'subKick' with a list in every tuple slot, each walked across the
-- kinetics range on its own grid: a list of N items splits @[0,1]@ into N
-- equal windows exactly as 'kinPick' does (a shared edge belongs to the upper
-- window), and the item whose window holds the current 'kSignal' is the one
-- in force. The four lists are independent — three note lengths and four
-- onset patterns coexist, thirds against quarters — and a one-item list
-- means "always". A note keeps the maximum length of the window it started
-- under even if the signal has moved on before its auto-off falls due.
--
-- @
-- subKick' d k root
--   ( [ 1, 1\/2, 1\/4 ]                          -- held, 2 beats, 1 beat
--   , [ \"[1]\/2\", \"[1(3,8)]\/2\", \"[1(3,8,2)]\" ] -- onsets, sparse to busy
--   , [ \"[~]\", \"[~ ~ ~ 1]\/2\" ]                 -- manual offs
--   , [ \"1*4\", \"[1*4, 1(3,8,2)]\" ] )           -- kick
-- @
subKick' :: Pattern Double
          -> IK
          -> (P.Progression -> [[Int]])
          -> ([Time], [String], [String], [String])
          -> Pattern ValueMap
subKick' dyn k voiceFunc (maxDurs, subOnStrs, subOffStrs, kickStrs) =
  let (kin, chordPat) = k
      bar = slow 4 . parseBP_E
      subOnPat  = kinPick k (map bar subOnStrs)
      subOffPat = kinPick k (map bar subOffStrs)
      kickPat   = kinPick k (map bar kickStrs)
      -- The longest a note may sound, per window, in cycles: maxDur of a
      -- bar, or no limit of its own for a maxDur of 1 or more.
      capPat = kinPick k [ pure (if m >= 1 then subLook else m * 4) | m <- maxDurs ]
      progPat = fmap PC.triadLayer (kProg kin)
      uniqueProgs = nub (map PC.triadLayer (kProgs kin))
      cache = [(p, let raw = voiceFunc p
                       norm = map normalizeToSubRange raw
                       nc = length norm
                   in (norm, nc))
              | p <- uniqueProgs]
      cacheForced = foldr (\(_, (ns, cnt)) acc -> sum ns `seq` cnt `seq` acc) () cache
      lookupCache prog = case lookup prog cache of
        Just hit -> hit
        Nothing  -> let raw = voiceFunc prog
                    in (map normalizeToSubRange raw, length raw)
  in cacheForced `seq` innerJoin $ fmap (\prog ->
       subKickCoreP (lookupCache prog) subOnPat subOffPat capPat kickPat chordPat dyn k
     ) progPat

-- |How far ahead and behind a sub note's end is looked for, in cycles: the
-- longest a note with no limit of its own can sound.
subLook :: Time
subLook = 8

-- |Cached subKick core: takes pre-computed (normPitches, nChords), the
-- onset pattern, the manual offs, the per-note length caps and the kick
-- pattern, and carries the note-duration logic. The sub's LEDs are not
-- emitted here: the SC-side coordinator derives them from outgoing MIDI on
-- ch 10. The kick's lamp is the one exception, lit and put out by CC 32
-- beside each kick, since a one-shot leaves the coordinator no note length
-- to show.
subKickCoreP :: ([Int], Int)
              -> Pattern Bool
              -> Pattern Bool
              -> Pattern Time
              -> Pattern Bool
              -> Pattern Int
              -> Pattern Double
              -> IK
              -> Pattern ValueMap
subKickCoreP (normPitches, nChords) subOnPat subOffPat capPat kickPat chordPat dyn k
  | nChords == 0 = silence
  | otherwise =
  let
    ledCC num cval = midicmd "control"
                  # ctlNum (fromIntegral num)
                  # control (fromIntegral cval)

    dynGate = fmap (> 0) dyn
    thru = s "thru" # midichan 9
    chordIdx = fmap (\i -> (i - 1) `mod` nChords) chordPat

    -- Note-ons with pitch sampled once per onset, then each whole extended to
    -- its own end and emitted as a real note (legato 1 -> SuperDirt sends the
    -- note-off on that end). The ends a note can meet are the manual offs,
    -- the sub notes that sound after it, and a rest of the chord selection,
    -- through which nothing is held.
    soundingOns = mask dynGate subOnPat
    subOnsets = struct soundingOns $
      innerJoin (fmap (\ci ->
        midinote (pure $ fromIntegral (normPitches !! (ci `mod` nChords)))
        # amp dyn
      ) chordIdx)
    subPattern = holdToNext subLook (stack [subOffPat, soundingOns, restOnsets chordPat]) capPat subOnsets # legato 1

    -- Kick: fixed MIDI 24 (C0 in MPC notation), one-shot.
    kickPattern = struct kickPat $ midinote 24 # sustain 0.01 # amp 1
    kickLedOn  = (1/64) ~> (struct kickPat $ ledCC (32 :: Int) (1 :: Int))
    kickLedOff = (1/64) ~> (struct ((pure (1/8)) ~> kickPat) $ ledCC (32 :: Int) (0 :: Int))

    subGroup  = ki (0.1, 1) k $ subPattern # thru
    kickGroup = ki (0.2, 1) k $ stack
      [ kickPattern # thru
      , kickLedOn # thru, kickLedOff # thru
      ]

  in stack [subGroup, kickGroup]

-- | Explicit 16-step (2-bar) boolean grids, one stroke per position, for
-- clave and cascara feels. Use with @struct@ or @mask@ on any instrument or
-- drum part.
--
-- @32@ is the 3-2 orientation; @23@ is the 2-3 rotation (@2 \<~@ over the
-- @\/4@ two-bar span swaps the halves). Onset positions are 1-indexed.
son32, son23, rumba32, rumba23, bossa32, bossa23,
  bellpat32, bellpat23 :: Pattern Bool
son32     = "[1 0 0 1 0 0 1 0 0 0 1 0 1 0 0 0]/4"   -- son clave 3-2:   1 4 7 11 13
son23     = 2 <~ son32
rumba32   = "[1 0 0 1 0 0 0 1 0 0 1 0 1 0 0 0]/4"   -- rumba clave 3-2: 1 4 8 11 13
rumba23   = 2 <~ rumba32
bossa32   = "[1 0 0 1 0 0 0 1 0 0 1 0 0 1 0 0]/4"   -- bossa clave 3-2: 1 4 8 11 14
bossa23   = 2 <~ bossa32
bellpat32 = "[1 0 1 0 1 1 0 1 1 0 1 1 0 1 0 1]/4"   -- bell / cascara:  1 3 5 6 8 9 11 12 14 16
bellpat23 = 2 <~ bellpat32
