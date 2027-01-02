-- |
-- Module      : Harmonic.Interface.Tidal.Devices.MPCStudioSpec
-- Description : Pins the pad matrix: the layout rule, the letter anchor, the shades, and its reading of a form
module Harmonic.Interface.Tidal.Devices.MPCStudioSpec (spec) where

import Test.Hspec
import qualified Data.Map.Strict as Map
import Harmonic.Interface.Tidal.Devices.MPCStudio
import Harmonic.Interface.Tidal.Info (layersAt)
import Harmonic.Interface.Tidal.Orchestra (instrumentRange, voiceLines, VoiceLines(..), Voice(..))
import Harmonic.Rules.Types.ProgressionContext (Layer(..))
import qualified Sound.Osc.Fd as Osc
import Harmonic.Interface.Tidal.Score (inKey)
import Harmonic.Interface.Tidal.Form (IK, iK, rh)
import Harmonic.Interface.Tidal.Arranger (fuse)
import Harmonic.Interface.Tidal.Bridge (warp)
import Harmonic.Rules.Types.Harmony (Movement(..), mkCadenceStatePCs)
import Harmonic.Rules.Types.Pitch (NoteName(..), mkPitchClass, pitchClass)

-- Pad pitches as note names, sharps for the black keys.
names :: [Int] -> String
names = unwords . map (\p -> words "C C# D D# E F F# G G# A A# B" !! (p `mod` 12))

spec :: Spec
spec = describe "MPC Studio pad matrix (thirds up, fourths across, anchored on the letter C)" $ do
  let major = [0, 2, 4, 5, 7, 9, 11]
      mode r ivs = letterOffsets r (map ((+ pitchClass r) . mkPitchClass) ivs)
      state r ivs = mkCadenceStatePCs r Unison ivs

  it "a third up each row and a fourth across, eased at the two corners" $
    map padIndex [1 .. 16] `shouldBe` [0, 2, 5, 8,  1, 4, 7, 10,  3, 6, 9, 12,  5, 8, 11, 13]

  it "the route across the pads is an unbroken two-octave scale" $
    map padIndex [1, 5, 2, 9, 6, 3, 10, 7, 4, 11, 8, 15, 12, 16] `shouldBe` [0 .. 13]

  it "pads 13 and 4 repeat pads 3 and 14" $
    (padIndex 13, padIndex 4) `shouldBe` (padIndex 3, padIndex 14)

  describe "letterOffsets" $ do
    it "gives each letter the mode's accidental" $ do
      mode G major `shouldBe` Just [0, 2, 4, 6, 7, 9, 11]      -- F#
      mode F major `shouldBe` Just [0, 2, 4, 5, 7, 9, 10]      -- Bb
      mode B major `shouldBe` Just [1, 3, 4, 6, 8, 10, 11]     -- five sharps

    it "follows the root's written name across the octave seam" $ do
      mode Gb major `shouldBe` Just [-1, 1, 3, 5, 6, 8, 10]    -- Cb lies below C
      mode F' major `shouldBe` Just [1, 3, 5, 6, 8, 10, 11]    -- E# on the letter E

    it "names no letters for a set that is not seven notes" $
      mode C [0, 2, 4, 7, 9] `shouldBe` Nothing

  describe "padHarmony" $ do
    let g = padHarmony (Just (state G [0, 4, 7]), Just (state G [0, 2, 4, 7, 9]), Just (state G major))

    it "G major reads as the author's diagram, bottom row first" $
      names (padPitches g) `shouldBe` "C E A D D G C F# F# B E A A D G B"

    it "spans two octaves from the bottom-left pad" $
      (minimum (padPitches g), maximum (padPitches g)) `shouldBe` (0, 23)

    it "shades the root, the chord tones and the pentatonic" $
      padShades g `shouldBe` [0, 1, 1, 2,  2, 3, 0, 0,  0, 2, 1, 1,  1, 2, 3, 2]

    it "with no harmony the pads are the naturals, unshaded" $
      padHarmony (Nothing, Nothing, Nothing)
        `shouldBe` PadHarmony [0, 4, 9, 14,  2, 7, 12, 17,  5, 11, 16, 21,  9, 14, 19, 23] (replicate 16 0)

  describe "padBase" $ do
    it "starts the pads on the C whose two octaves sit best inside the instrument" $
      map (fmap padBase . instrumentRange) ["flute", "violin1", "cello", "contrabass", "horn", "continuo"]
        `shouldBe` map Just [60, 72, 48, 36, 48, 48]

    it "takes the most of a range narrower than two octaves" $
      padBase <$> instrumentRange "timpani" `shouldBe` Just 36

  describe "padBanks" $ do
    it "puts four octaves across the instrument, D the lowest, with the home octave among them" $ do
      let banks n = (\r -> (padBanks r, padBase r)) <$> instrumentRange n
      map banks ["harp", "oboe", "contrabass", "violin1", "continuo"]
        `shouldBe` map Just [(36, 60), (48, 60), (12, 36), (48, 72), (24, 48)]

    it "always reaches the home octave from one of the four buttons" $
      [ (padBase r - padBanks r) `elem` [0, 12, 24, 36]
      | n <- ["flute", "piccolo", "oboe", "clarinet", "bassoon", "horn", "trombone", "basstrom", "harp", "timpani", "continuo", "violin1", "violin2", "viola", "cello", "contrabass"]
      , Just r <- [instrumentRange n] ] `shouldSatisfy` and

  describe "stripSegment" $ do
    it "a form's position fills from the top: segment 0 at the start, 8 at the end" $
      map (stripSegment . Left) [0, 0.5, 0.999, 1] `shouldBe` [(0, 0), (0, 4), (0, 8), (0, 8)]

    it "a kinetics level is one segment, full at the top and none at the bottom" $
      map (stripSegment . Right) [1, 0.5, 0] `shouldBe` [(1, 0), (1, 4), (1, 8)]

  it "reads the mode in play from a form" $ do
    let air = iK 52 [rh 1 1 1 key] (warp "<1 [1 2 1 1] 3 1 2 1>") :: IK
        key = fuse [inKey D "major", inKey D "lydian", inKey E "harmonic minor"]
        at t = names . padPitches . padHarmony <$> layersAt air id Map.empty t
    at 0 `shouldBe` Just "C# E A D D G C# F# F# B E A A D G B"     -- D major
    at 5 `shouldBe` Just "C# E A D D G# C# F# F# B E A A D G# B"   -- bar 2, beat 2: D lydian

  describe "blends on the pads" $ do
    let vl = voiceLines { soprano = "0", alto = "1", tenor = "[0 1]*4" }

    it "one note as long as its pattern is held; a longer pattern is its notes over its period" $ do
      padSteps "0" `shouldBe` PadSteps 1 [(0, 1, 0)]
      padSteps "0/4" `shouldBe` PadSteps 4 [(0, 4, 0)]
      padSteps "[0 1]*4" `shouldBe` PadSteps 1 [ (k / 8, 1 / 8, fromEnum (odd (floor (k :: Rational) :: Int))) | k <- [0 .. 7] ]

    it "a pattern's rests are gaps, and its period is the bars it takes" $ do
      padSteps "[0 ~ 2 3]/4" `shouldBe` PadSteps 4 [(0, 1, 0), (2, 1, 2), (3, 1, 3)]
      psPeriod (padSteps "[0 1 2]/3") `shouldBe` 3
      psPeriod (padSteps "<0 1>") `shouldBe` 2

    it "a line reads its voice's steps and octave, and carries its band" $ do
      let l = line "horn" T (0.4, 1) vl Alto8vb
      (plName l, plLayer l, plBand l, plOctave l) `shouldBe` ("horn", T, (0.4, 1), -1)
      padSteps (plDegrees l) `shouldBe` PadSteps 1 [(0, 1, 1)]
      plOctave (line "violin1" M (0, 1) vl Soprano8va) `shouldBe` 1

    it "a name alone is that instrument on the pad's own note, at every level" $ do
      let PadBlend [l] = "oboe"
      (plName l, plLayer l, plBand l, plOctave l) `shouldBe` ("oboe", M, (0, 1), 0)
      padSteps (plDegrees l) `shouldBe` PadSteps 1 [(0, 1, 0)]

    it "gives every layer's notes for a bar, in the order of Layer" $ do
      let key = inKey D "major"
      take 3 (padLayers key 0) `shouldBe` [[2, 6, 9], [2, 4, 6, 9, 11], [1, 2, 4, 6, 7, 9, 11]]
      length (padLayers key 0) `shouldBe` length [minBound .. maxBound :: Layer]
      padLayers key 5 `shouldBe` padLayers key 0   -- a bar past the end wraps

    it "the first line places the pads: for the notes they must send for it to sound in its range" $ do
      let Just violins = instrumentRange "violin1"
      padPlace violins 0 `shouldBe` (padBase violins, padBanks violins)
      padPlace violins 1 `shouldBe` (60, 36)       -- an octave under the violins' own 72 and 48

    it "sends the bridge each line's channel, range, layer, octave, band, period and notes" $ do
      let ls = [ (13, (55, 105), line "violin1" M (0, 1) vl Soprano8va), (3, (38, 94), line "clarinet" T (0, 0.4) vl Tenor) ]
          m  = blendMessage (60, 36) ls
      take 3 m `shouldBe` map Osc.int32 [60, 36, 2]
      take 5 (drop 3 m) `shouldBe` map Osc.int32 [13, 55, 105, 2, 1]
      length m `shouldBe` 3 + (9 + 3 * 1) + (9 + 3 * 8)
      m !! (3 + 12 + 3) `shouldBe` Osc.int32 0     -- the second line's layer: T

    it "sends the tempo and the layers' notes behind the harmony" $ do
      let h = padHarmony (Nothing, Nothing, Nothing)
          m = harmonyMessage h 1.5 [[0, 4, 7], [], [0, 2]]
      length m `shouldBe` 32 + 1 + (1 + 3) + 1 + (1 + 2)
      drop 33 m `shouldBe` map Osc.int32 [3, 0, 4, 7, 0, 2, 0, 2]
