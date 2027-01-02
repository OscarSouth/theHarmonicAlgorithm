-- |
-- Module      : Harmonic.Interface.Tidal.Instruments
-- Description : MIDI channel routing and instrument shorthand for TidalCycles
--
-- Provides the channel-assignment helpers every MIDI line in the library
-- routes through, and the studio-rig channel map. Device and section
-- launchers (@wind@, @strg@, @brss@, @perc@; @grnd@, @hmnx@, @s101@, @gnlr@)
-- are NOT defined here — they are composed per-performance in the .tidal
-- files (documents\/ALGORITHMIC_ORCHESTRATION.md for the orchestra,
-- documents\/LIVE_ENVIRONMENT.md for the studio rig) and in the Pulsar
-- snippets, each block owning its channel with the @ch N@ postfix. Library
-- code never carries a launcher's name: a block and a wrapper of the same
-- name would shadow each other in the session.

module Harmonic.Interface.Tidal.Instruments (
    -- * Channel shorthand
    p10, p11, p12, p13, p14, p15, p16,
    ch,
    syn,
    MidiChannel(..),
    Chan,

    -- * Studio rig
    -- $studioRig
    pad, padbank,

    -- * Velocity
    vel,

    -- * Controllers
    ccLevel,
) where

import Sound.Tidal.Context

-- | Route a pattern to a MIDI channel, by position. @p10@ is MIDI channel 10
-- (@midichan 9@, zero-indexed) through @p16@ on channel 16.
--
-- Postfix onto any pattern:
--
-- @d1 $ p14 $ n "0 3 5 7"@
--
-- Use 'ch' when the channel number is computed rather than literal.
p10, p11, p12, p13, p14, p15, p16 :: Pattern ValueMap -> Pattern ValueMap
p10 = (\pat -> pat # s "thru" # midichan 9)
p11 = (\pat -> pat # s "thru" # midichan 10)
p12 = (\pat -> pat # s "thru" # midichan 11)
p13 = (\pat -> pat # s "thru" # midichan 12)
p14 = (\pat -> pat # s "thru" # midichan 13)
p15 = (\pat -> pat # s "thru" # midichan 14)
p16 = (\pat -> pat # s "thru" # midichan 15)

-- $studioRig
-- The JV-1010 orchestra owns a separate, library-fixed map
-- ("Harmonic.Interface.Tidal.Orchestra"); the studio rig is the one below,
-- block names as the snippets launch them. Every channel has exactly one
-- owner; the blocks set it with @ch N@ (documents\/LIVE_ENVIRONMENT.md).
--
-- @
-- 1 grnd  grand piano (soft)        9 k909 \/ kgrv  drum machines
-- 2 mini  Minimoog pad (soft)      10 subk \/ kmpc  MPC sub, kit, 12-step LEDs
-- 3 DFAM osc1                      11 hmnx  MPC harmonics keygroup
-- 4 DFAM osc2                      12 slce  MPC misc-sample kit
-- 5 DFAM step trigger (steptrig)   13 s101  Roland S-1 (s1 controls)
-- 6 m32   Moog Mother-32           14 gnlr  P-6 G.CH  granular engine
-- 7 jura  Juno poly bells (soft)   15 smpl  P-6 S.CH  pads, 48 one-shots
-- 8 walk  bass line                16 auto  P-6 Auto CH focused pad + program change
-- @
--
-- On the devices: the DFAM's MIDI-to-CV answers on 3, 4 and 5, the
-- Mother-32 on 6, the S-1 on 13, and the P-6's Auto, S.CH and G.CH on 16, 15
-- and 14. The P-6 takes program changes on 16 only, so the auto layer shares
-- that channel with them.

-- | MPC misc-sample pad @n@ (1..16 = MIDI 36..51, bank A) on channel 12, the
-- @slce@ block's channel, baked in like the JV1010 drum voices. One note per
-- cycle: inside a 'Harmonic.Interface.Tidal.Form.mark' cue it fires once; for
-- rhythm, @struct \"1 ~ ~ ~\" (pad 4)@.
pad :: Int -> ControlPattern
pad padN = midinote (fromIntegral (35 + padN)) # sustain 0.1 # ch (12 :: Int)

-- | A level of 0 to 1 as a controller value. It is held to the range, so a
-- number typed past either end goes out as 0 or 127 and never as a byte
-- MIDI has no room for.
ccLevel :: Double -> Double
ccLevel v = max 0 (min 1 v) * 127

-- | 'pad' addressed as the MPC lays it out: pad @n@ (1..16) of bank @b@, the
-- banks being successive sets of sixteen pads, not MIDI bank select.
-- @padbank 1 3@ is pad 1 of bank C = 'pad' 33 = MIDI 68; bank A is @pad@ itself.
padbank :: Int -> Int -> ControlPattern
padbank padN bk = pad (padN + 16 * (bk - 1))

-- | Set the MIDI channel, counted from 1, so @ch 1@ is MIDI channel 1.
-- The general form of 'p10' .. 'p16'; used internally by every orchestral
-- instrument in "Harmonic.Interface.Tidal.Orchestra".
--
-- Channels 17 to 32 are the second port's 1 to 16, written with 'syn': a
-- module on an interface and soft synths inside the machine each keep
-- sixteen. A channel that is none (0, 33, 'syn' with nothing added) is an
-- error, met when the pattern is first asked for.
ch :: MidiChannel a => a -> Pattern ValueMap
ch c = s "thru" # midichan (wire <$> onPort c)
  where
    wire (Chan port k)
      | k >= 1 && port + k >= 1 && port + k <= 32 = fromIntegral (port + k - 1)
      | port > 0 && k == 0 = error "ch: syn is a port. A channel on it is syn |+ N:  ch (syn |+ 4)  or  ch $ syn |+ 4"
      | otherwise = error ("ch: there is no channel " ++ show (port + k) ++ " (1 to 16 on the first port, 17 to 32 on the second)")

-- | What 'ch' takes: a channel number, or 'syn' with a number added.
class MidiChannel a where
  -- | The channel, with the port it is on.
  onPort :: a -> Pattern Chan

instance MidiChannel Int where onPort = pure . fromIntegral
-- | A bare number at the prompt is read as this.
instance MidiChannel Integer where onPort = pure . fromInteger
instance a ~ Chan => MidiChannel (Pattern a) where onPort = id

-- | A channel and the port it is on: the channels before the port's first,
-- then the channel counted on that port. A number is a channel of the
-- first port.
data Chan = Chan Int Int
  deriving (Eq, Show)

instance Num Chan where
  Chan p j + Chan q k = Chan (p + q) (j + k)
  Chan p j - Chan q k = Chan (p - q) (j - k)
  Chan p j * Chan q k = Chan (p * q) (j * k)
  abs (Chan p k)      = Chan (abs p) (abs k)
  signum (Chan p k)   = Chan (signum p) (signum k)
  fromInteger k       = Chan 0 (fromInteger k)

-- | The second port. A channel on it is a number added: @syn |+ 4@ is its
-- channel 4.
--
-- @
-- let o = ch $ syn |+ 3
-- note \"0 4 7\" # ch (syn |+ 3) # legato 1
-- @
--
-- Where a machine has one port the second port's channels play on it, so a
-- piece written for the second port needs no change there. 'syn' goes
-- inside 'ch' with its number: @ch syn |+ 3@ is refused when it is played,
-- and @# ch 3 |+ syn@ does not type-check.
syn :: Pattern Chan
syn = pure (Chan 16 0)

-- | Velocity, as an alias for the @amp@ control. Multiply onto a pattern to
-- scale it:
--
-- @, violin1 T (0,1) k vl grid Soprano |* vel 0.7@
vel :: Pattern Double -> Pattern ValueMap
vel = pF "amp"
