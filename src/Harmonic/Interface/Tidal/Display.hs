-- |
-- Module      : Harmonic.Interface.Tidal.Display
-- Description : 4-character LED display feed for the 12 Step controller
--
-- Broadcasts the truth from the Tidal side; SuperCollider paints what it
-- receives.
--
-- * CC 113 — bar number (1..8) at each chord onset; 0 on bar-off, an eighth
--   of a cycle later.
-- * CC 114 \/ CC 115 — 14-bit form loop length (high @\<\< 7 .|. low@). Zero
--   means atemporal (@lK@, or a single-node @iK@) and the counter cells stay
--   blank.
-- * CC 117 \/ CC 118 — 14-bit current form-local position, sampled 30 times a
--   cycle. Derived from the same cycle time that drives the form
--   interpolation, so the displayed value is always in lockstep with the
--   form's kinetics — no anchor signal needed.
--
-- SuperCollider owns CC 50-53, the display cells themselves; these are only
-- the signals feeding them. Both functions return a pattern, so the launcher
-- decides which stream carries it:
--
-- @, display order k@, where the boot file's @display@ plays
-- @p \"displayClock\" $ displayClock (assembleK order k)@ and starts the info
-- panel (bars; @display'@ = seconds; @order@ is @\"\"@ for a piece played as
-- written)
module Harmonic.Interface.Tidal.Display
  ( displayClock
  , displayClock'
  ) where

import Sound.Tidal.Context
import Data.Fixed (mod')
import Harmonic.Interface.Tidal.Form (IK, Kinetics(..))

-- | Counter cells show the current BAR NUMBER (1-indexed) within the form
-- loop. One bar is four cycles, so the count ticks in lockstep with the chord
-- selection. The primed variant shows seconds instead.
--
-- The bar is the number 'Harmonic.Interface.Tidal.Form.rh' and
-- 'Harmonic.Interface.Tidal.Form.mark' take (bar 1 = the start), so a cue
-- written at 61 fires as the counter reads 61: values run 1 to the loop's
-- length in bars.
displayClock :: IK -> ControlPattern
displayClock = clockWith (1 / 4) 1

-- | As 'displayClock', but the counter cells show elapsed SECONDS within the
-- form loop (time-unit doctrine: unprimed = bars, primed = seconds).
--
-- Seconds are counted exactly, as the form places its sections: the number
-- 'Harmonic.Interface.Tidal.Form.at' and 'Harmonic.Interface.Tidal.Form.mark''
-- take, so a cue written at 30 fires as the counter turns to 30, not while
-- rounding still holds it at 29. Values run from 0 (the first second of the
-- loop displays "0").
displayClock' :: IK -> ControlPattern
displayClock' k = clockWith secsPerCycle 0 k
  where
    bpm          = kBpm (fst k)
    secsPerCycle = if bpm > 0 then 60 / toRational bpm else 0

-- The feed for a counter in units of @perCycle@ per cycle, its first value
-- @first@. The loop length and the count are exact, phase-locked to cycle 0,
-- so the counter stays in lockstep with the form. Bar 0, the negative cycles
-- @runSync@ opens on, and an atemporal form broadcast 0, which SuperCollider
-- shows blank.
--
-- Emission rate comes from the /structural/ side: Tidal's @#@ is @|>@, which
-- reads structure from the left and only samples values from the right, so
-- the 30-a-cycle carrier on the CC 117\/118 lines sets the rate (about 56 Hz
-- at cps 1.867, catching each change of the count) and a @segment@ on the
-- count would change nothing.
clockWith :: Rational -> Int -> IK -> ControlPattern
clockWith perCycle first k =
  stack
    [ -- Bar onset: CC 113 = current bar (clamped to 1..8)
      (1/64) ~> (struct (fmap (const True) (snd k)) $
        thruCh10 # midicmd "control" # ctlNum 113
          # control (fmap (fromIntegral . min 8) (snd k)))
      -- Bar off: CC 113 = 0 at +1/8 cycle (P1 blank between flashes)
    , (1/64) ~> (struct ((pure (1/8)) ~> fmap (const True) (snd k)) $
        thruCh10 # midicmd "control" # ctlNum 113 # control 0)
      -- Loop length, high byte
    , thruCh10 # midicmd "control" # ctlNum 114 # control (pure (fromIntegral (loopInt `div` 128)))
      -- Loop length, low byte
    , thruCh10 # midicmd "control" # ctlNum 115 # control (pure (fromIntegral (loopInt `mod` 128)))
      -- Current form-local count, high byte
    , thruCh10Fast # midicmd "control" # ctlNum 117 # control (byte (`div` 128))
      -- Current form-local count, low byte
    , thruCh10Fast # midicmd "control" # ctlNum 118 # control (byte (`mod` 128))
    ]
  where
    thruCh10     = s "thru" # midichan 9             -- 1 event / cycle (constant CCs, struct-driven onsets)
    thruCh10Fast = fast 30 (s "thru") # midichan 9   -- 30 events / cycle
    loopLen = kLoopCycles (fst k) * perCycle
    loopInt = floor loopLen :: Int
    current = if loopInt >= 1
      then sig $ \t -> if t < 0 then 0 else fromIntegral (floor ((t * perCycle) `mod'` loopLen) + first :: Int) :: Double
      else pure 0
    byte f = fmap (\x -> fromIntegral (f (floor x :: Int)) :: Double) current
