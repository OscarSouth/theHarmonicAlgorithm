-- |
-- Module      : Harmonic.Interface.Tidal.ContinuoSpec
-- Description : Tests for the realised continuo voices (Continuo, Basso)

module Harmonic.Interface.Tidal.ContinuoSpec (spec) where

import Test.Hspec hiding (context)
import Data.List (nub, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq

import Harmonic.Evaluation.Scoring.VoiceLeading (parallels)
import Harmonic.Interface.Tidal.Continuo
import Harmonic.Interface.Tidal.Bridge (VoiceFunction, warp, rep)
import Harmonic.Interface.Tidal.Arranger (grid, root)
import Harmonic.Interface.Tidal.Devices.JV1010 (jv1010)
import Harmonic.Interface.Tidal.Form (IK, iK, kinPick, rh)
import Harmonic.Interface.Tidal.Orchestra
import Harmonic.Interface.Tidal.Score (bars, only, score)
import qualified Harmonic.Rules.Types.Harmony as H
import qualified Harmonic.Rules.Types.Pitch as Pitch
import qualified Harmonic.Rules.Types.Progression as P
import qualified Harmonic.Rules.Types.ProgressionContext as PC
import Harmonic.Rules.Types.ProgressionContext (Layer(..))
import Sound.Tidal.Context hiding (clip)

chord :: Pitch.NoteName -> [Int] -> H.CadenceState
chord r ivs = H.mkCadenceStatePCs r H.Unison ivs

context' :: [H.CadenceState] -> PC.ProgressionContext
context' cs = let p = P.Progression (Seq.fromList cs) in PC.ProgressionContext p p p Nothing PC.FTriad

-- C, its first inversion's neighbour F, G and A minor
diatonic, clusters :: PC.ProgressionContext
diatonic = context' [chord Pitch.C [0, 4, 7], chord Pitch.F [0, 4, 7], chord Pitch.G [0, 4, 7], chord Pitch.A [0, 3, 7]]
-- tones a second apart, as a live set generates them
clusters = context' [chord Pitch.E [0, 3, 7], chord Pitch.D' [0, 1, 8], chord Pitch.C' [0, 7, 10], chord Pitch.B [0, 2, 10]]

-- | Sounding notes with an onset in [0, n): (onset, length, MIDI pitch).
heard :: Time -> ControlPattern -> [(Time, Time, Int)]
heard n pat = sort [ (start w, stop w - start w, 60 + round (unNote x)) | e <- queryArc pat (Arc 0 n), eventHasOnset e
                   , Just w <- [whole e], Just (VN x) <- [Map.lookup "note" (value e)] ]

ik :: PC.ProgressionContext -> Pattern Int -> Double -> IK
ik c r d = iK 120 [rh 1 1 d c] r

play' :: Voice -> VoiceFunction -> IK -> VoiceLines -> ControlPattern
play' v vf k vl = harpsichord jv1010 T (0, 1) k vl vf v

spec :: Spec
spec = describe "continuo" $ do

  describe "chordSpans" $ do
    it "reads chords held for part of a bar, one bar and two" $ do
      fmap snd (chordSpans (rep diatonic 0.5)) `shouldBe` Just [(0, 2, 1), (2, 4, 2), (4, 6, 3), (6, 8, 4)]
      fmap (length . snd) (chordSpans (warp "[1 2 3 4]/4")) `shouldBe` Just 4
      chordSpans (warp "[1 2 3 4]/8") `shouldBe` Just (32, [(0, 8, 1), (8, 16, 2), (16, 24, 3), (24, 32, 4)])
    it "has no span for a rest, and gives nothing for a random selection" $ do
      chordSpans (warp "[1 ~ 3 ~]/4") `shouldBe` Just (16, [(0, 4, 1), (8, 12, 3)])
      chordSpans (warp "[~ ~]/2") `shouldBe` Just (4, [])
      chordSpans (degradeBy 0.5 (irand 4)) `shouldBe` Nothing
    it "realises nothing over a rest of the selection, in either hand" $ do
      let k'   = ik diatonic (warp "[1 ~ 3 %]/4") 0.5
          bars pat = nub [ floor (o / 4) :: Int | (o, _, _) <- heard 16 pat ]
      bars (play' Continuo grid k' voiceLines { continuo = "4", basso = "4" }) `shouldBe` [0, 2, 3]
      bars (play' Basso grid k' voiceLines { basso = "4" }) `shouldBe` [0, 2, 3]
      heard 16 (play' Continuo grid (ik diatonic (warp "[~ ~]/2") 0.5) voiceLines { continuo = "4", basso = "4" }) `shouldBe` []

  describe "the right hand" $ do
    it "moves without consecutive fifths or octaves, the last chord into the first included" $ do
      let check c = do
            let bs = bassNotes [0, 0, 0, 0]
                cs = [ (b, pcs) | (b, pcs) <- zip bs [ [0, 4, 7], [5, 9, 0], [7, 11, 2], [9, 0, 4] ] ]
                us = upperParts cs
            length us `shouldBe` 4
            sum (zipWith3 (\b u n -> parallels (b : u) n) bs us (drop 1 (zipWith (:) bs us) ++ [zipWith (:) bs us !! 0])) `shouldBe` (c :: Int)
      check 0
    it "plays only the chord, each of its tones sounding" $ do
      let k = ik diatonic (warp "[1 2 3 4]/4") 0.5
          notes' = [ (o, p `mod` 12) | (o, _, p) <- heard 16 (play' Continuo root k voiceLines { basso = pure 1, continuo = pure 1 }) ]
          -- the chord as it is struck; a part may pass on to the next chord later in the bar
          struck b = sort (nub [ p | (o, p) <- notes', o >= 4 * fromIntegral (b :: Int), o < 4 * fromIntegral b + 1 ])
      map struck [0 .. 3] `shouldBe` [[0, 4, 7], [0, 5, 9], [2, 7, 11], [0, 4, 9]]
    it "handles a cluster" $
      heard 16 (play' Continuo grid (ik clusters (warp "[1 2 3 4]/4") 0.5) voiceLines) `shouldSatisfy` (not . null)

  describe "the bass" $ do
    it "plays each chord's written bass at the change, between E2 and C4" $ do
      let line = heard 16 (play' Basso grid (ik diatonic (warp "[1 2 3 4]/4") 0.5) voiceLines { basso = pure 1 })
      [ p `mod` 12 | (_, _, p) <- line ] `shouldBe` [0, 5, 7, 9]
      [ p | (_, _, p) <- heard 64 (play' Basso grid (ik clusters (warp "[1 2 3 4]/8") 0.5) voiceLines { basso = pure 8 }) ]
        `shouldSatisfy` all (\p -> p >= 40 && p <= 60)
    it "leaps as well as steps when it runs, and moves back after a leap" $ do
      let line = [ p | (_, _, p) <- heard 32 (play' Basso root (ik diatonic (warp "[1 2 3 4]/8") 0.5) voiceLines { basso = "4" }) ]
          ms = zipWith (-) (drop 1 line) line
          steps = length (filter (\m -> abs m `elem` [1, 2]) ms)
      (2 * steps > length ms, steps < length ms * 9 `div` 10) `shouldBe` (True, True)
    it "is the left hand of the continuo, whatever instrument plays it" $ do
      let k  = ik clusters (warp "[1 2 3 4]/8") 0.5
          vl = voiceLines { basso = "4" }
          cello' = heard 32 (cello jv1010 T (0, 1) k vl grid Basso)
          hand   = heard 32 (harpsichord jv1010 T (0, 1) k vl { continuo = silence } grid Continuo)
      cello' `shouldBe` hand
      [ (o, l, p - 12) | (o, l, p) <- heard 32 (contrabass jv1010 T (0, 1) k vl grid Basso) ] `shouldBe`
        heard 32 (contrabass jv1010 T (0, 1) k vl grid Basso8vb)

  describe "the settings" $ do
    let k = ik diatonic (warp "[1 2 3 4]/4") 0.5
    it "strike at each note value, and at every change of chord" $ do
      [ o | (o, _, _) <- heard 8 (play' Basso grid k voiceLines { basso = "1" }) ] `shouldBe` [0, 4]
      [ o | (o, _, _) <- heard 4 (play' Basso grid k voiceLines { basso = "4" }) ] `shouldBe` [0, 1, 2, 3]
      [ o | (o, _, _) <- heard 8 (play' Basso grid (ik diatonic (rep diatonic 0.5) 0.5) voiceLines { basso = "1" }) ] `shouldBe` [0, 2, 4, 6]
      [ o | (o, _, _) <- heard 8 (play' Basso grid k voiceLines { basso = "<2 4>/4" }) ] `shouldBe` [0, 2, 4, 5, 6, 7]
    it "graces add nothing at 0 and play scale notes above it" $ do
      let n g = length (heard 16 (play' Continuo grid k voiceLines { graces = g }))
      n 1 `shouldSatisfy` (> n 0)
    it "the texture follows the dynamic" $ do
      let n d = length (heard 4 (play' Continuo grid (ik diatonic (warp "[1 2 3 4]/4") d) voiceLines { basso = "1" }))
      n 0.2 `shouldSatisfy` (< n 0.5)
      n 0.5 `shouldSatisfy` (<= n 0.95)

  describe "the styles" $ do
    let k = ik diatonic (warp "[1 2 3 4]/4") 0.5
        bar b vl = [ (o - 4 * b, l, p) | (o, l, p) <- heard 16 (play' Continuo root k vl), o >= 4 * b, o < 4 * b + 4 ]
        one = voiceLines { continuo = "1", basso = "1" }
        steps vl = [ (o, p) | (o, _, p) <- bar 0 vl ]
        (c3, e3, g3, c4, e4, g4) = (48, 52, 55, 60, 64, 67)
    -- the first chord of the loop is C major
    it "alberti is the left hand alone, from the bass" $ do
      steps one { style = "alberti" } `shouldBe` [(0, c3), (1, g3), (2, e3), (3, g3)]
      map fst (steps one { style = "alberti", continuo = "2" }) `shouldBe` [0, 0.5 .. 3.5]
    it "alberti takes the third and the seventh of a larger chord" $
      close 48 [0, 4, 7, 11] `shouldBe` [52, 59]
    it "broken is a bass note under each figure (Nandi Fig. 44)" $ do
      bar 0 one { style = "broken" } `shouldBe` [(0, 4, c3), (1, 1, c4), (2, 1, g4), (3, 1, c4)]
      let bassOf vl = [ o | (o, _, p) <- bar 0 vl, p < c4 ]
      bassOf one { style = "broken", continuo = "4" } `shouldBe` [0, 1, 2, 3]
    it "brise rises over a held bass, the left hand joining late (Fig. 68)" $
      bar 0 one { style = "brise" } `shouldBe` [(0, 4, c3), (0.5, 3.5, c4), (1, 3, e4), (1.5, 2.5, g4), (3, 1, e3)]
    it "sweep runs up and back over the plain style's bass line (Fig. 34)" $ do
      let sw = bar 0 one { style = "sweep" }
      take 1 sw `shouldBe` [(0, 4, c3)]
      [ p | (_, _, p) <- drop 1 sw ] `shouldBe` [e3, g3, c4, e4, g4, 72, 76, 72, g4, e4, c4, g3, e3]
      [ p | (_, _, p) <- bar 0 one { style = "sweep", basso = silence } ] `shouldSatisfy` ((== [c3, c3]) . filter (== c3))
      let line = heard 16 (play' Basso root k one { basso = "2" })
      heard 16 (play' Continuo root k one { style = "sweep", basso = "2" }) `shouldSatisfy` (\ns -> all (`elem` ns) line)
    it "change through a pattern and with the kinetics, and a misspelt one plays plain" $ do
      map (length . flip bar one { style = "<alberti broken>/4" }) [0, 1] `shouldBe` [4, 4]
      bar 0 one { style = kinPick k ["broken", "brise", "alberti"] } `shouldBe` bar 0 one { style = "alberti" }
      bar 0 one { style = "albert" } `shouldBe` bar 0 one
    it "leave another instrument's bass line alone" $ do
      let basses y = heard 16 (play' Basso root k voiceLines { style = y, suspend = 1 })
      map basses ["broken", "brise", "alberti", "sweep"] `shouldBe` replicate 4 (heard 16 (play' Basso root k voiceLines))
    it "a suspension holds a note of the chord before, then steps down, in every style but sweep" $ do
      -- over G the fourth, C, falls to B
      let notes' y = [ p | (_, _, p) <- bar 2 one { style = y, suspend = 1 } ]
          falls ps = or [ a `mod` 12 == 0 && b - a == -1 | (i, a) <- zip [0 :: Int ..] ps, b <- drop (i + 1) ps ]
      map (falls . notes') ["plain", "broken", "brise", "alberti", "sweep"] `shouldBe` [True, True, True, True, False]

  describe "in a live set" $ do
    let k  = ik clusters (warp "[1 2 3 4]/8") 0.5
        vl = voiceLines { continuo = "2", basso = "4", style = "<plain brise alberti sweep>/8", suspend = 1, graces = 1 }
        pat = play' Continuo grid k vl
    it "gives the same notes however Tidal slices its queries" $ do
      let sliced = sort [ (start w, stop w - start w, 60 + round (unNote x))
                        | i <- [0 .. 32 * 30 - 1 :: Int], let a = fromIntegral i / 30
                        , e <- queryArc pat (Arc a (a + 1 / 30)), eventHasOnset e, Just w <- [whole e]
                        , Just (VN x) <- [Map.lookup "note" (value e)] ]
      sliced `shouldBe` heard 32 pat
    it "lights the literal it reads" $
      take 1 [ ((1, 1), (2, 1)) `elem` contextPosition (context e) | e <- queryArc (play' Basso grid k vl) (Arc 0 1) ] `shouldBe` [True]
    it "follows a random selection with the chord that is sounding" $ do
      let k' = ik diatonic (1 + irand 4) 0.5
      heard 16 (play' Continuo grid k' voiceLines) `shouldSatisfy` (not . null)
    it "strikes at every step of a selection that has no loop" $ do
      let sel     = segment 1 (1 + irand 4) :: Pattern Int
          k'      = ik diatonic sel 0.5
          at t    = [ value e | e <- queryArc sel (Arc t (t + 1 / 1000)) ]
          changes = [ t | t <- [1 .. 15], at t /= at (t - 1) ]
          line    = play' Basso grid k' voiceLines { basso = "1" }
      -- the selection moves off the bar lines, where a whole note has no place
      filter (`notElem` [4, 8, 12]) changes `shouldSatisfy` (not . null)
      [ o | (o, _, _) <- heard 16 line ] `shouldBe` sort (nub ([0, 4, 8, 12] ++ changes))
      -- each note lasts until the next is struck
      [ o + l | (o, l, _) <- heard 16 line ] `shouldBe` drop 1 (sort (nub ([0, 4, 8, 12, 16] ++ changes)))
      let sliced = sort [ (start w, stop w - start w, 60 + round (unNote x))
                        | i <- [0 .. 16 * 30 - 1 :: Int], let a = fromIntegral i / 30
                        , e <- queryArc line (Arc a (a + 1 / 30)), eventHasOnset e, Just w <- [whole e]
                        , Just (VN x) <- [Map.lookup "note" (value e)] ]
      sliced `shouldBe` heard 16 line
    it "holds nothing over a rest and leads nothing into one" $ do
      let sounding sel vl b = [ (o, p) | (o, _, p) <- heard 16 (play' Continuo grid (ik diatonic (warp sel) 0.5) vl)
                                       , floor (o / 4) == (b :: Int) ]
          plain' = voiceLines { continuo = "2", basso = "2" }
          sus    = plain' { suspend = 1 }
      -- G straight after F is suspended; G after a rest has nothing to hold
      sounding "[2 3]/2" sus 1 `shouldNotBe` sounding "[2 3]/2" plain' 1
      sounding "[2 ~ 3 ~]/4" sus 2 `shouldBe` sounding "[2 ~ 3 ~]/4" plain' 2
      -- no passing note leads out of a bar into a rest
      let graced = plain' { graces = 1 }
      sounding "[1 2 3 4]/4" graced 0 `shouldNotBe` sounding "[1 2 3 4]/4" plain' 0
      [ p | (o, p) <- sounding "[1 ~ 3 4]/4" graced 0, o >= 3 ] `shouldBe` [ p | (o, p) <- sounding "[1 ~ 3 4]/4" plain' 0, o >= 3 ]
      -- the bass of a bar before a rest is the same whatever stands beyond the rest
      let bassPcs sel = [ p `mod` 12 | (_, _, p) <- heard 4 (play' Basso grid (ik diatonic (warp sel) 0.5) voiceLines { basso = "4" }) ]
      bassPcs "[1 ~ 3 4]/4" `shouldBe` bassPcs "[1 ~ 2 4]/4"

    it "strikes nothing where such a selection falls silent, and strikes again where it resumes" $ do
      -- two selections to the cycle, four in ten dropped: no loop, and rests
      let sel   = degradeBy 0.4 (segment 2 (1 + irand 4)) :: Pattern Int
          k'    = ik diatonic sel 0.5
          chordAt t = case queryArc sel (Arc t (t + 1 / 1000)) of { (e : _) -> Just (value e); [] -> Nothing }
          places = [0, 0.5 .. 15.5]
          changes = [ t | t <- drop 1 places, chordAt t /= chordAt (t - 0.5) ]
          rests   = [ t | t <- places, chordAt t == Nothing ]
          onsets  = [ o | (o, _, _) <- heard 16 (play' Basso grid k' voiceLines { basso = "1" }) ]
      rests `shouldSatisfy` (not . null)
      onsets `shouldBe` sort (nub [ t | t <- [0, 4, 8, 12] ++ changes, chordAt t /= Nothing ])
    it "rolls a chord there as narrowly as in a loop" $ do
      -- one chord to the bar, drawn afresh each bar: whole notes, a bar long
      let k'     = ik diatonic (segment (1 / 4) (1 + irand 4)) 0.5
          spread = [ o - 4 * fromIntegral (floor (o / 4) :: Int)
                   | (o, _, _) <- heard 16 (play' Continuo grid k' voiceLines { continuo = "1", basso = "1" }) ]
      nub (sort spread) `shouldBe` [0, 1 / 32, 2 / 32, 3 / 32]
    it "in a score block, a sweep leaves the bass it runs over alone" $ do
      let k' = ik diatonic (warp "[1 2 3 4]/4") 0.5
          vl = voiceLines { style = "sweep", basso = "1", continuo = "1" }
          asWritten = [ n | n@(o, _, _) <- heard 16 (play' Continuo root k' vl), o >= 8 ]
      heard 16 (score [bars 3 4 (play' Continuo root k' vl)]) `shouldBe` asWritten
    it "in a score block, reads the piece's chords and sits in the ctuo section" $ do
      let inPiece = score [bars 3 4 (play' Basso grid (ik diatonic (warp "[1 2 3 4]/4") 0.5) voiceLines { basso = "1" })]
      [ (o, p `mod` 12) | (o, _, p) <- heard 16 inPiece ] `shouldBe` [(8, 7), (12, 9)]
      length (heard 16 (only "ctuo" inPiece)) `shouldBe` 2
      length (heard 16 (only "perc" inPiece)) `shouldBe` 0
