{-# LANGUAGE ScopedTypeVariables #-}
-- |
-- Module      : Harmonic.Interface.Tidal.Devices.MPCStudio
-- Description : The MPC Studio's sixteen pads as a pitch matrix that follows the harmony
--
-- The pads play the mode in force, laid out so the hand keeps one shape in
-- every key: a third up each row, a fourth across each column, two octaves
-- from the bottom-left pad to the top-right.
--
-- @
--  A  D' G' B'        6  9 12 14
--  F  B  E' A'        4  7 10 13
--  D  G  C' F'        2  5  8 11
--  C  E  A  D'        1  3  6  9      (scale steps, C major shown)
-- @
--
-- The bottom-left and top-right pads each sit one step nearer their
-- neighbours than the rule gives, so the route 1 → 14 is an unbroken scale;
-- two pads on each side repeat a note of the other.
--
-- The anchor is the letter, not the tonic: the bottom-left pad is always some
-- C, and the mode supplies each letter's accidental. A pad therefore never
-- changes letter when the harmony changes: it moves by its accidental only.
--
-- The two octaves start on a C chosen for the instrument ('padBase'), so the
-- pads fall inside what it can play. The four bank buttons are four octaves
-- across its range, D the lowest ('padBanks'); pressing the jog wheel returns
-- to the one they started on.
--
-- The touch strip is a control Tidal reads (@strip@ in the boot file), and its
-- lights show where the kinetics stand ('stripSegment').
--
-- Each pad carries a shade for the light under it: the chord's root, a chord
-- tone, a note of the pentatonic, or another note of the mode (unlit).
--
-- What a pad sounds is a blend ('PadBlend'): one instrument on the pad's own
-- note, or several, each a 'line' with its own steps. A step is counted from
-- the note under the finger, in the line's layer: 0 is the pad's note, 1 the
-- next chord tone above it on @T@ or the next note of the mode on @M@. A line
-- sounds while the kinetics are in its band, so the blend under the hand
-- changes as they move. Steps that are a pattern play in tempo from the press
-- until the lift.
--
-- This module is the layout. The bridge that reads the pads, plays the notes
-- and lights the pads is @live\/system\/mpc-studio.scd@, which takes the
-- messages sent from here.
module Harmonic.Interface.Tidal.Devices.MPCStudio
  ( PadHarmony(..)
  , padIndex
  , letterOffsets
  , padHarmony
  , sendHarmony
  , padBase
  , padBanks
  , padsAt
  , padsCh
    -- * Blends
  , PadLine(..)
  , PadBlend(..)
  , blend
  , line
  , PadSteps(..)
  , padSteps
  , padLayers
  , padPlace
  , blendMessage
  , sendBlend
  , harmonyMessage
  , sendHarmonyWith
  , sendKinetics
  , stripSegment
  , sendStrip
  ) where

import Control.Exception (SomeException, try)
import Data.Foldable (toList)
import Data.List (elemIndex, nub, sort, sortOn)
import Data.Maybe (fromMaybe)
import Data.String (IsString(..))
import qualified Sound.Osc.Fd as Osc
import qualified Sound.Osc.Transport.Fd.Udp as Osc
import Sound.Tidal.Context (Pattern, Time, ArcF(..), EventF(..), eventHasOnset, queryArc)

import qualified Harmonic.Rules.Types.Harmony as H
import Harmonic.Rules.Types.Pitch (NoteName, PitchClass, pitchClass, unPitchClass)
import qualified Harmonic.Rules.Types.ProgressionContext as PC
import Harmonic.Rules.Types.ProgressionContext (Layer(..))
import Harmonic.Rules.Types.Progression (Progression(..))
import Harmonic.Interface.Tidal.Orchestra (Voice, VoiceLines, vlGet, voiceOct)

-- | What the sixteen pads play and show, pad 1 (bottom-left) first, row by row.
data PadHarmony = PadHarmony
  { padPitches :: [Int]   -- ^ semitones above the bottom-left pad's C natural
  , padShades  :: [Int]   -- ^ 3 the chord's root, 2 a chord tone, 1 in the pentatonic, 0 otherwise
  } deriving (Eq, Show)

-- | The scale step, counted from 0, under pad @n@ (1–16).
padIndex :: Int -> Int
padIndex n = max 0 (min 13 (2 * r + 3 * c - 1))
  where (r, c) = (n - 1) `divMod` 4

-- | A seven-note mode as the pitch of each letter C D E F G A B, in semitones
-- above C natural: the root keeps its written letter and each degree above it
-- takes the next. Nothing unless the set is seven notes including the root.
letterOffsets :: NoteName -> [PitchClass] -> Maybe [Int]
letterOffsets rootName pcs
  | length degrees == 7, take 1 degrees == [0] = Just [ offsetOf l | l <- [0 .. 6] ]
  | otherwise = Nothing
  where
    rootPc    = unPitchClass (pitchClass rootName)
    degrees   = sort (nub [ (unPitchClass p - rootPc) `mod` 12 | p <- pcs ])
    rootL     = fromMaybe 0 (elemIndex (take 1 (show rootName)) (map pure "CDEFGAB"))
    -- the root as written: its natural letter, moved by its accidental
    rootSemis = natural rootL + case drop 1 (show rootName) of { "#" -> 1; "b" -> -1; _ -> 0 }
    offsetOf l = let k = (l - rootL) `mod` 7
                     wrapped = if rootL + k > 6 then 12 else 0
                 in rootSemis + degrees !! k - wrapped
    natural l = [0, 2, 4, 5, 7, 9, 11] !! l

-- | The pads for a chord, a pentatonic and a mode. A mode that is not seven
-- notes (a chromatic bar, a six-note overlap) leaves the pads on the naturals.
padHarmony :: (Maybe H.CadenceState, Maybe H.CadenceState, Maybe H.CadenceState) -> PadHarmony
padHarmony (chord, penta, mode) = PadHarmony pitches (map shade pitches)
  where
    letters = fromMaybe [0, 2, 4, 5, 7, 9, 11] (mode >>= \m -> letterOffsets (H.stateCadenceRoot m) (pcsOf m))
    pitches = [ 12 * o + letters !! l | n <- [1 .. 16], let (o, l) = padIndex n `divMod` 7 ]
    rootPc  = maybe (-1) (unPitchClass . pitchClass . H.stateCadenceRoot) chord
    shade p
      | p `mod` 12 == rootPc     = 3
      | within chord p           = 2
      | within penta p           = 1
      | otherwise                = 0
    within layer p = maybe False (\cs -> (p `mod` 12) `elem` map unPitchClass (pcsOf cs)) layer

-- The pitch classes a bar sounds.
pcsOf :: H.CadenceState -> [PitchClass]
pcsOf cs = [ iv + pitchClass (H.stateCadenceRoot cs) | iv <- H.cadenceIntervals (H.stateCadence cs) ]

-- | Tell the bridge what the pads now play and show.
sendHarmony :: PadHarmony -> IO ()
sendHarmony h = sendBridge (Osc.message "/mpc/harmony" (map Osc.int32 (padPitches h ++ padShades h)))

-- | The C the bottom-left pad starts on for an instrument of this range (MIDI
-- notes): the one whose two octaves lie most inside the range, and of those
-- the nearest its middle, the lower on a tie.
padBase :: (Int, Int) -> Int
padBase (lo, hi) = snd (minimum [ ((negate (inside c), abs (2 * c + 23 - lo - hi)), c) | c <- [0, 12 .. 108] ])
  where inside c = max 0 (min hi (c + 23) - max lo c + 1)

-- | The lowest C of the four octaves the bank buttons reach, D the lowest and
-- A the highest: the four, with 'padBase' among them, that take in the most
-- of the range, and of those the nearest its middle.
padBanks :: (Int, Int) -> Int
padBanks r@(lo, hi) = snd (minimum [ ((negate (inside d), abs (2 * d + 59 - lo - hi)), d) | d <- lows ])
  where
    home = padBase r
    lows = [ d | d <- [home - 36, home - 24, home - 12, home], d >= 0 ]
    inside d = max 0 (min hi (d + 59) - max lo d + 1)

-- | Point the pads at a MIDI channel (1–16): the bottom-left pad starts on the
-- MIDI note @home@, a C, and the bank buttons reach the four octaves from
-- @low@ up. Channel 0 switches the pads off.
padsAt :: Int -> Int -> Int -> IO ()
padsAt c home low = sendBridge (Osc.message "/mpc/pads" (map Osc.int32 [c, home, low]))

-- | Point the pads at a MIDI channel, starting on C3 with bank B as home.
padsCh :: Int -> IO ()
padsCh c = padsAt c 48 24

-- | One instrument of a blend on the pads: the rig's name for it, the layer
-- its steps are counted in, the kinetics band it sounds in, its octave from
-- the pad, and the steps it plays.
data PadLine = PadLine
  { plName    :: String
  , plLayer   :: Layer
  , plBand    :: (Double, Double)
  , plOctave  :: Int
  , plDegrees :: Pattern Int
  }

-- | What the pads sound. A string is that instrument alone on the pad's own
-- note at every kinetics level, so @pads \"oboe\"@ is a blend of one line.
newtype PadBlend = PadBlend { padLines :: [PadLine] }

instance IsString PadBlend where
  fromString name = PadBlend [PadLine name M (0, 1) 0 (pure 0)]

-- | A blend from its lines. The first leads: the pads sit in its register.
--
-- @
-- unisono = do
--   let vl = voiceLines { soprano = \"0\", alto = \"1\" }
--   blend
--     [ line \"violin1\"  M (0,1)   vl Soprano8va
--     , line \"horn\"     M (0.4,1) vl Soprano
--     , line \"clarinet\" T (0,0.4) vl Alto
--     ]
-- @
blend :: [PadLine] -> PadBlend
blend = PadBlend

-- | A line of a blend, written as a block's line is without the two things
-- that mean nothing under a finger (the piece's @k@, which the pads follow
-- anyway, and a voicing function): the instrument, the layer, the kinetics
-- band, the voice lines and the voice that picks one and its octave.
line :: String -> Layer -> (Double, Double) -> VoiceLines -> Voice -> PadLine
line name lyr band vl v = PadLine name lyr band (voiceOct v) (vlGet v vl)

-- | Steps as the bridge plays them: the cycles before they repeat, and each
-- note's onset, length (both in cycles) and step.
data PadSteps = PadSteps
  { psPeriod :: Time
  , psNotes  :: [(Time, Time, Int)]
  } deriving (Eq, Show)

-- | A step pattern over its period, the shortest of 1, 2, 3, 4, 6, 8, 12 and
-- 16 cycles it repeats at (16, four bars, for one that repeats at none). One
-- note as long as the period is a held note: the bridge does not strike it
-- again.
padSteps :: Pattern Int -> PadSteps
padSteps pat = PadSteps period (notes 0 period)
  where
    horizon = 48
    notes a b = sortOn (\(o, _, _) -> o)
      [ (start w - a, stop w - start w, value e)
      | e <- queryArc pat (Arc a b), eventHasOnset e, Just w <- [whole e] ]
    repeats q = all (\k -> notes (k * q) ((k + 1) * q) == notes 0 q) (takeWhile (\k -> (k + 1) * q <= horizon) [1 ..])
    period = case filter repeats [1, 2, 3, 4, 6, 8, 12] of
      (q : _) -> q
      []      -> 16

-- | The pitch classes of every layer at bar @i@ of a context, in the order of
-- 'Layer' (@T S M TS TM SM TSM PT@): what a step is counted through.
padLayers :: PC.ProgressionContext -> Int -> [[Int]]
padLayers ctx i = [ pcs (PC.layer lyr ctx) | lyr <- [minBound .. maxBound] ]
  where
    pcs prog = case toList (unProgression prog) of
      []   -> []
      bars -> sort (nub (map unPitchClass (pcsOf (bars !! (i `mod` length bars)))))

-- | Where the pads sit for a blend whose first line has this range (MIDI
-- notes) and octave: the bottom-left pad's C and the C of bank D, placed for
-- the notes the pads must send for that line to sound in its range.
padPlace :: (Int, Int) -> Int -> (Int, Int)
padPlace (lo, hi) octave = (padBase r, padBanks r)
  where r = (lo - 12 * octave, hi - 12 * octave)

-- | A blend for the bridge, each line with the channel (1–16) and range (MIDI
-- notes) the rig gives its instrument: the pads' home and low C, the number
-- of lines, then per line its channel, range, layer (its place in 'Layer'),
-- octave, band, period, number of notes, and each note's onset, length and
-- step.
blendMessage :: (Int, Int) -> [(Int, (Int, Int), PadLine)] -> [Osc.Datum]
blendMessage (home, low) ls = map Osc.int32 [home, low, length ls] ++ concatMap one ls
  where
    one (c, (lo, hi), l) =
      let PadSteps period ns = padSteps (plDegrees l)
      in map Osc.int32 [c, lo, hi, fromEnum (plLayer l), plOctave l]
         ++ map float [fst (plBand l), snd (plBand l), fromRational period]
         ++ [Osc.int32 (length ns)]
         ++ concat [ [float (fromRational o), float (fromRational d), Osc.int32 n] | (o, d, n) <- ns ]

-- | Put a blend on the pads.
sendBlend :: (Int, Int) -> [(Int, (Int, Int), PadLine)] -> IO ()
sendBlend place ls = sendBridge (Osc.message "/mpc/blend" (blendMessage place ls))

-- | The harmony for the bridge with what a blend needs beside it: the tempo
-- in cycles a second, then each layer's pitch classes ('padLayers'), every
-- list behind its length.
harmonyMessage :: PadHarmony -> Double -> [[Int]] -> [Osc.Datum]
harmonyMessage h cps layers =
  map Osc.int32 (padPitches h ++ padShades h) ++ [float cps]
  ++ concat [ map Osc.int32 (length pcs : pcs) | pcs <- layers ]

-- | Tell the bridge the harmony, the tempo and the layers' notes.
sendHarmonyWith :: PadHarmony -> Double -> [[Int]] -> IO ()
sendHarmonyWith h cps layers = sendBridge (Osc.message "/mpc/harmony" (harmonyMessage h cps layers))

-- | Tell the bridge where the kinetics stand, 0–1: which lines of a blend a
-- strike sounds.
sendKinetics :: Double -> IO ()
sendKinetics x = sendBridge (Osc.message "/mpc/kinetics" [float x])

float :: Double -> Osc.Datum
float = Osc.float

-- | What the touch strip's nine lights show for 'Harmonic.Interface.Tidal.Info.kineticsAt':
-- a mode and a segment counted from the top. Mode 0 is a form's position,
-- lit from the top down to the segment; mode 1 is a kinetics level, one
-- segment lit, full kinetics at the top.
stripSegment :: Either Double Double -> (Int, Int)
stripSegment (Left p)  = (0, ninth p)
stripSegment (Right v) = (1, 8 - ninth v)

ninth :: Double -> Int
ninth x = max 0 (min 8 (floor (x * 9)))

-- | Tell the bridge what the strip's lights show.
sendStrip :: (Int, Int) -> IO ()
sendStrip (mode, segment) = sendBridge (Osc.message "/mpc/strip" [Osc.int32 mode, Osc.int32 segment])

-- The bridge listens in sclang. Nothing listening is not an error.
sendBridge :: Osc.Message -> IO ()
sendBridge m = do
  r <- try (Osc.withTransport (Osc.openUdp "127.0.0.1" 57120) (\u -> Osc.sendMessage u m))
  either (\(_ :: SomeException) -> pure ()) pure r
