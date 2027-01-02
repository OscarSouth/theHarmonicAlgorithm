-- |
-- Module      : Harmonic.Interface.Tidal.Devices.Symphonic
-- Description : The Symphonic rig: a sampled orchestra in a plugin host, one voice per track
--
-- The orchestra with no hardware: BBC Symphony Orchestra Discover hosted in
-- Mixbus, reached over the IAC bus. Each track holds one instrument behind a
-- filter that passes one channel and one note range
-- (@live\/system\/mixbus\/channel-pass.lua@), so the sixteen channels are the
-- layout below and a channel can feed several tracks:
--
-- * 6 — the trombones: tenor from C3 up, bass below;
-- * 8 — the timpani, written at pitch (the filter moves them to the sampler's
--   keys, which sit an octave above the sound);
-- * 10 — the untuned percussion on 48–74, with the tubular bells above it on
--   75–91 (the filter moves them down an octave to the bells' own keys). The
--   MPC's lane (0–32) and the harmonic-state notes (108–119) fall outside
--   both ranges and reach nothing;
-- * 12 — pizzicato, split across the four string sections by register.
--
-- Every string section has its own channel, as on the NanoSynth, so two lines
-- may share a pitch. The continuo is the piano. The sampler's own reverb is
-- turned down from here and its expression and gain put at rest
-- ('symphonicSetup'); the room is a convolution on a bus in the host.
--
-- The kit is the sampler's /Untuned Percussion – Hits/, fifteen keys with one
-- hit each. They were identified by measurement (spectrum and decay of each
-- key against the instruments the library lists), not from a published map:
--
-- @
-- 48 bass drum      57 tambourine   65 castanets    72 rattle
-- 50 bass drum 2    59 tam-tam      67 snare 2      74 woodblock
-- 52 military drum  60 snare        69 anvil
-- 53 cymbal         62 tenor drum   71 piatti
--                   64 triangle
-- @
--
-- The kit has no snare roll and no side stick: a roll is one stroke, and the
-- side stick is the castanets' click.
module Harmonic.Interface.Tidal.Devices.Symphonic
  ( symphonic
  , symphonicReverb, symphonicRest, symphonicSetup
  ) where

import Sound.Tidal.Context
import Harmonic.Interface.Tidal.Instruments (ch)
import Harmonic.Interface.Tidal.Orchestra (Rig(..), noArt)
import Harmonic.Interface.Tidal.Devices.NanoSynth (nanoTable)

-- | The Symphonic orchestra.
symphonic :: Rig
symphonic = Rig
  { rigName       = "Symphonic"
  , rigFlute      = 1
  , rigOboe       = 2
  , rigClarinet   = 3
  , rigBassoon    = 4
  , rigHorn       = 5
  , rigTrombone   = 6
  , rigBasstrom   = 6
  , rigHarp       = 11
  , rigTimpani    = 8
  , rigViolin1    = 13
  , rigViolin2    = 14
  , rigViola      = 16
  , rigCello      = 15
  , rigContrabass = 9
  , rigBassdrum    = Just (48, 10)
  , rigTamtam      = Just (59, 10)
  , rigTambourine  = Just (57, 10)
  , rigTriangle    = Just (64, 10)
  , rigWoodblock   = Just (74, 10)
  , rigCrashcymbal = Just (71, 10)   -- the piatti
  , rigRidecymbal  = Just (53, 10)   -- the suspended cymbal, struck
  , rigChimes      = Just (86, 10)   -- the D5 tubular bell, written an octave up
  , rigSnaredrum   = Just ((60, 60, 60, 60, 65), 10)
  , rigPizz       = ch (12 :: Int)
  , rigSpicc      = noArt
  , rigMarc       = noArt
  , rigLegg       = noArt
  , rigArco       = noArt
  , rigContinuo   = 7
  , rigSetup      = symphonicSetup
  }

-- | The sampler's own reverb (CC19) per channel, 0–1. Zero everywhere: the
-- hall is the host's. Raise a channel to give that voice some of the
-- sampler's room as well.
symphonicReverb :: [(Int, Double)]
symphonicReverb = [ (c, 0) | c <- [1 .. 16] ]

-- | The sampler's own expression (CC11) and gain (CC7), each with the value
-- at which it does nothing: full expression, and the gain that is unity. The
-- balance is on the host's faders and assumes both are here. A controller
-- that moves one leaves it moved, and the host saves that with the session.
symphonicRest :: [(Int, Int)]
symphonicRest = [(11, 127), (7, 80)]

-- | Cold configuration: the reverb table, then expression and gain at rest on
-- every channel. Each of those goes out a step under its value and then at
-- it: the sampler ignores a controller that repeats the value it last had
-- from one, and it starts out believing that was 127. The quarter over keeps
-- the value its own when the number is cut to a whole one on the way out.
symphonicSetup :: [ControlPattern]
symphonicSetup = nanoTable 19 symphonicReverb
  : [ nanoTable num [ (c, min 127 (fromIntegral v + 0.25) / 127) | c <- [1 .. 16] ]
    | (num, rest) <- symphonicRest, v <- [rest - 1, rest] ]
