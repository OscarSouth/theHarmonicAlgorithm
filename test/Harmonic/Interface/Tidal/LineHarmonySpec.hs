-- |
-- Module      : Harmonic.Interface.Tidal.LineHarmonySpec
-- Description : Smoke tests for the walking-bass Tidal interface
module Harmonic.Interface.Tidal.LineHarmonySpec (spec) where

import Test.Hspec

import qualified Harmonic.Rules.Types.Progression as P
import qualified Harmonic.Rules.Types.Harmony as H
import qualified Harmonic.Rules.Types.ProgressionContext as PC
import Harmonic.Interface.Tidal.Form (Kinetics(..))
import Harmonic.Interface.Tidal.Groove (fund)
import Harmonic.Interface.Tidal.LineHarmony
import Harmonic.Interface.Tidal.Bridge (warp, rep)
import Harmonic.Traversal.WalkingBass (closestMidMidi, walkLine, walkLineJ, walkLineDynWith)
import Harmonic.Interface.Tidal.Arranger (root)
import Harmonic.Interface.Tidal.Score (inKey)
import Harmonic.Evaluation.Analysis.KeyArea (chordscale)
import qualified Harmonic.Rules.Import.Jazz as J
import qualified Harmonic.Rules.Types.Pitch as Pt
import qualified Data.Set as Set
import Data.Maybe (isJust)

import qualified Data.Sequence as Seq
import qualified Data.Map.Strict as Map
import Sound.Tidal.Context

-------------------------------------------------------------------------------
-- Fixtures
-------------------------------------------------------------------------------

testProgression :: P.Progression
testProgression = P.Progression $ Seq.fromList
  [ H.initCadenceState 0 "C" [0,4,7]
  , H.initCadenceState 0 "G" [0,4,7]
  , H.initCadenceState 0 "A" [0,3,7]
  , H.initCadenceState 0 "F" [0,4,7]
  ]

fullKin :: P.Progression -> Kinetics
fullKin pr = Kinetics (pure 1.0) (pure 1.0) (pure (PC.fromProgression pr)) [(PC.fromProgression pr)] 0 0 0 0 (const True) (pure 0) (sig id) silence

mutedKin :: P.Progression -> Kinetics
mutedKin pr = Kinetics (pure 0.0) (pure 1.0) (pure (PC.fromProgression pr)) [(PC.fromProgression pr)] 0 0 0 0 (const True) (pure 0) (sig id) silence

kinAt :: Double -> P.Progression -> Kinetics
kinAt v pr = Kinetics (pure v) (pure 1.0) (pure (PC.fromProgression pr)) [PC.fromProgression pr] 0 0 0 0 (const True) (pure 0) (sig id) silence

-------------------------------------------------------------------------------
-- Onset helpers (mirrors BridgeSpec)
-------------------------------------------------------------------------------

queryOnsets :: ControlPattern -> Arc -> [(Rational, Double)]
queryOnsets pat arc =
  [ (start (part ev), noteVal)
  | ev <- queryArc pat arc
  , isOnset ev
  , Just noteVal <- [extractNote (value ev)]
  ]
  where
    isOnset ev = case whole ev of
      Just w  -> start w == start (part ev)
      Nothing -> False
    extractNote vm = case Map.lookup "note" vm of
      Just (VN n) -> Just (unNote n)
      Just (VF v) -> Just v
      _           -> Nothing

onsetCount :: ControlPattern -> Arc -> Int
onsetCount pat arc = length (queryOnsets pat arc)

onsetNotes :: ControlPattern -> Arc -> [Double]
onsetNotes pat arc = map snd (queryOnsets pat arc)

-------------------------------------------------------------------------------
-- Spec
-------------------------------------------------------------------------------

spec :: Spec
spec = do
  describe "lineHarmony" $ do

    it "produces events from a simple beat pattern" $ do
      let chordSel = parseBP_E "1" :: Pattern Int
          result  = lineHarmony (pure 1.0) (fullKin testProgression, chordSel) fund
                      [parseBP_E "[1 2 3 4]"]
      onsetCount result (Arc 0 1) `shouldSatisfy` (> 0)

    it "returns silence for empty progression" $ do
      let emptyProg = P.Progression Seq.empty
          chordSel  = parseBP_E "1" :: Pattern Int
          result    = lineHarmony (pure 1.0) (fullKin emptyProg, chordSel) fund
                        [parseBP_E "[1 2 3 4]"]
      onsetCount result (Arc 0 1) `shouldBe` 0

    it "beat 1 event at bar 0 equals walking-bass first note (Tidal-shifted)" $ do
      let chordSel = parseBP_E "1" :: Pattern Int
          result   = lineHarmony (pure 1.0) (fullKin testProgression, chordSel) fund
                       [parseBP_E "1"]
          notes    = onsetNotes result (Arc 0 1)
          -- Bar 0 anchors at the register-centre instance of the root: MIDI
          -- 36 (C2), emitted as note -12 after the tidalNoteOffset=48 shift.
          expected = fromIntegral (closestMidMidi 0 - 48) :: Double
      take 1 notes `shouldBe` [expected]

    it "kinetics windowing: upper window plays at high kinetics" $ do
      -- N=2 list ["~", "[1 2 3 4]"]: window 1 = (0.5, 1] → playing pattern.
      let chordSel = parseBP_E "1" :: Pattern Int
          result   = lineHarmony (pure 1.0) (fullKin testProgression, chordSel) fund
                       [parseBP_E "~", parseBP_E "[1 2 3 4]"]
      onsetCount result (Arc 0 1) `shouldSatisfy` (> 0)

    it "kinetics windowing: lower window plays at low kinetics" $ do
      -- N=2 list ["~", "[1 2 3 4]"]: window 0 = [0, 0.5) → silence pattern.
      let chordSel = parseBP_E "1" :: Pattern Int
          result   = lineHarmony (pure 1.0) (mutedKin testProgression, chordSel) fund
                       [parseBP_E "~", parseBP_E "[1 2 3 4]"]
      onsetCount result (Arc 0 1) `shouldBe` 0

    it "kinetics windowing: an edge belongs to the upper window" $ do
      -- N=2 edge at 0.5 belongs to window 1; "[1 2 3 4]" plays, four onsets.
      let chordSel = parseBP_E "1" :: Pattern Int
          result   = lineHarmony (pure 1.0) (kinAt 0.5 testProgression, chordSel) fund
                       [parseBP_E "~", parseBP_E "[1 2 3 4]"]
      onsetCount result (Arc 0 1) `shouldBe` 4

    it "kinetics windowing: N=3 mid-kinetics activates middle window" $ do
      -- N=3 windows: [0, 1/3), [1/3, 2/3), [2/3, 1].
      -- kSignal=0.5 ∈ [1/3, 2/3) → middle pattern "[1 2 3 4]" plays.
      let chordSel = parseBP_E "1" :: Pattern Int
          result   = lineHarmony (pure 1.0) (kinAt 0.5 testProgression, chordSel) fund
                       [parseBP_E "~", parseBP_E "[1 2 3 4]", parseBP_E "~"]
      onsetCount result (Arc 0 1) `shouldSatisfy` (> 0)

    it "events stay within the cycle bounds" $ do
      let chordSel = parseBP_E "1" :: Pattern Int
          result   = lineHarmony (pure 1.0) (fullKin testProgression, chordSel) fund
                       [parseBP_E "[1 2 3 4]"]
          onsets   = queryOnsets result (Arc 0 1)
      all (\(t, _) -> t >= 0 && t < 1) onsets `shouldBe` True

  describe "resolvePerformedSeq" $ do

    it "rep s 1 resolves to sequential stored order" $ do
      let tc = PC.fromProgression testProgression
      resolvePerformedSeq (rep tc 1) `shouldBe` Just [1, 2, 3, 4]

    it "rep s 2 duplicates each bar in place" $ do
      let tc = PC.fromProgression testProgression
      resolvePerformedSeq (rep tc 2) `shouldBe` Just [1, 1, 2, 2, 3, 3, 4, 4]

    it "warp resolves to the written bar order" $ do
      resolvePerformedSeq (warp "[1 2 1 3]/4") `shouldBe` Just [1, 2, 1, 3]

    it "a constant selector resolves to a one-bar period" $ do
      resolvePerformedSeq (parseBP_E "1" :: Pattern Int) `shouldBe` Just [1]

    it "sub-bar selection falls back to Nothing" $ do
      resolvePerformedSeq (warp "[1 2]/1") `shouldBe` Nothing

    it "a bar of rest stands as the bar before it, round the loop" $ do
      resolvePerformedSeq (warp "[1 ~]/2") `shouldBe` Just [1, 1]
      resolvePerformedSeq (warp "[~ 2 ~ 3]/4") `shouldBe` Just [3, 2, 2, 3]
      resolvePerformedSeq (warp "[1 % 3 ~]/4") `shouldBe` Just [1, 1, 3, 3]

    it "a rest that is part of a bar falls back to Nothing" $ do
      resolvePerformedSeq (warp "[1 ~]/1") `shouldBe` Nothing

    it "the line plays nothing in a bar of rest, and the bar after enters on its root" $ do
      let k      = (fullKin testProgression, warp "[1 ~ 3 4]/4")
          line   = lineHarmony 1 k root [parseBP_E "[1 2 3 4]/4"]
          onsets = queryOnsets line (Arc 0 16)
          barOf (t, _) = floor (t / 4) :: Int
          pcsAt t = [ round n `mod` 12 :: Int | (o, n) <- onsets, o == t ]
      map (\b -> length (filter ((== b) . barOf) onsets)) [0, 1, 2, 3] `shouldBe` [4, 0, 4, 4]
      pcsAt 0 `shouldBe` [0]
      pcsAt 8 `shouldBe` [9]

    it "a chord that returns after a rest enters on its root, not as the second bar of a run" $ do
      let beat1s sel = [ round n `mod` 12 :: Int
                       | (t, n) <- queryOnsets (lineHarmony 1 (fullKin testProgression, warp sel) root [parseBP_E "[1 2 3 4]/4"]) (Arc 0 16)
                       , t == 4 * fromIntegral (floor (t / 4) :: Int) ]
      -- G, two bars of rest, G again: both on G
      beat1s "[2 ~ ~ 2]/4" `shouldBe` [7, 7]
      -- G twice running alternates to its fifth; after the rest it is G again
      beat1s "[2 2 ~ 2]/4" `shouldBe` [7, 2, 7]

    it "the bar before a rest does not lead into what follows the rest" $ do
      let lastOf sel = [ round n `mod` 12 :: Int
                       | (t, n) <- queryOnsets (lineHarmony 1 (fullKin testProgression, warp sel) root [parseBP_E "[1 2 3 4]/4"]) (Arc 0 8) ]
      -- the same two bars whatever chord stands beyond the rest
      take 8 (lastOf "[1 2 ~ 3]/4") `shouldBe` take 8 (lastOf "[1 2 ~ 4]/4")

  describe "performed-order walking" $ do

    -- One bar = 4 cycles; the beat pattern "[1 2 3 4]/4" emits one beat per
    -- cycle, so querying 4*P cycles yields the full performed period.
    let runWalk chordSel nBarsQ =
          let result = lineHarmony (pure 1.0)
                         (fullKin testProgression, chordSel) fund
                         [parseBP_E "[1 2 3 4]/4"]
          in onsetNotes result (Arc 0 (4 * fromIntegral (nBarsQ :: Int)))
        shifted line = [ fromIntegral m - 48 :: Double | bar <- line, m <- bar ]
        storedBars   = [ H.initCadenceState 0 "C" [0,4,7]
                       , H.initCadenceState 0 "G" [0,4,7]
                       , H.initCadenceState 0 "A" [0,3,7]
                       , H.initCadenceState 0 "F" [0,4,7] ]

    it "warp \"[1 2 1 3]/4\": the emitted line is the walk of the PERFORMED \
       \progression (approach tones aim at performed successors)" $ do
      let performed = P.fromCadenceStates
            [ storedBars !! 0, storedBars !! 1, storedBars !! 0, storedBars !! 2 ]
      runWalk (warp "[1 2 1 3]/4") 4 `shouldBe` shifted (walkLine fund performed)

    it "rep s 2: adjacent duplicate bars walk as neighbours, not verbatim copies" $ do
      let tc        = PC.fromProgression testProgression
          performed = P.fromCadenceStates (concatMap (replicate 2) storedBars)
          notes     = runWalk (rep tc 2) 8
      notes `shouldBe` shifted (walkLine fund performed)
      -- The two consecutive C-major bars differ (root-fifth beat-1 idiom).
      take 4 notes `shouldNotBe` take 4 (drop 4 notes)

    it "rep s 1 renders identically to the stored-order walk" $ do
      let tc = PC.fromProgression testProgression
      runWalk (rep tc 1) 4 `shouldBe` shifted (walkLine fund testProgression)

  describe "FJazz routing (bass-vocabulary side-channel)" $ do

    -- C13 C13 F13 G13sus4: corpus sets with no fifth, so the vocab path
    -- and the raw path produce audibly different lines.
    let mkJ nn ivs = H.mkCadenceStatePCs nn
          (H.toMovement (Pt.mkPitchClass 0) (Pt.mkPitchClass 0)) ivs
        prog13 = P.fromCadenceStates
          [ mkJ Pt.C [0,2,4,9,10], mkJ Pt.C [0,2,4,9,10]
          , mkJ Pt.F [0,2,4,9,10], mkJ Pt.G [0,2,5,9,10] ]
        kinFam fam =
          let ctx = (PC.fromProgression prog13) { PC.pcFamily = fam }
          in Kinetics (pure 1.0) (pure 1.0) (pure ctx) [ctx] 0 0 0 0 (const True) (pure 0) (sig id) silence
        runFam fam =
          let result = lineHarmony (pure 1.0) (kinFam fam, rep13 fam) root
                         [parseBP_E "[1 2 3 4]/4"]
          in [ n | (_, n) <- queryOnsets result (Arc 0 16) ]
        rep13 fam = rep ((PC.fromProgression prog13) { PC.pcFamily = fam }) 1
        vocab = [ J.bassVocabFor
                    [ Pt.unPitchClass iv
                    | iv <- H.cadenceIntervals (H.stateCadence cs) ]
                | cs <- foldr (:) [] (P.unProgression prog13) ]

    it "an FJazz context walks through the vocabulary path" $ do
      runFam PC.FJazz `shouldBe`
        [ fromIntegral m - 48 | bar <- walkLineJ root prog13 vocab, m <- bar ]

    it "the same progression under FTriad walks the raw sets (paths differ)" $ do
      runFam PC.FTriad `shouldBe`
        [ fromIntegral m - 48 | bar <- walkLine root prog13, m <- bar ]
      runFam PC.FTriad `shouldNotBe` runFam PC.FJazz

  describe "FPoly routing (the walk reads the foundation)" $ do
    it "an FPoly context walks its triad layer exactly like a plain context on that layer" $ do
      let mkT nn ivs = H.mkCadenceStatePCs nn
            (H.toMovement (Pt.mkPitchClass 0) (Pt.mkPitchClass 0)) ivs
          foundation = P.fromCadenceStates
            [ mkT Pt.C [0,4,7], mkT Pt.F [0,4,7], mkT Pt.G [0,4,7], mkT Pt.A [0,3,7] ]
          partnersS = P.fromCadenceStates
            [ mkT Pt.A [0,3,7], mkT Pt.D [0,3,7], mkT Pt.E [0,3,7], mkT Pt.C [0,4,7] ]
          partnersM = P.fromCadenceStates
            [ mkT Pt.E [0,3,7], mkT Pt.A [0,4,7], mkT Pt.B [0,3,7], mkT Pt.F [0,4,7] ]
          polyCtx = PC.ProgressionContext foundation partnersS partnersM Nothing PC.FPoly
          plainCtx = PC.fromProgression foundation
          runCtx ctx =
            let kin = Kinetics (pure 1.0) (pure 1.0) (pure ctx) [ctx] 0 0 0 0 (const True) (pure 0) (sig id) silence
                result = lineHarmony (pure 1.0) (kin, rep ctx 1) root
                           [parseBP_E "[1 2 3 4]/4"]
            in [ n | (_, n) <- queryOnsets result (Arc 0 16) ]
      runCtx polyCtx `shouldBe` runCtx plainCtx

  describe "declared and derived modes" $ do

    let mkT nn ivs = H.mkCadenceStatePCs nn
          (H.toMovement (Pt.mkPitchClass 0) (Pt.mkPitchClass 0)) ivs
        kinOf ctx = Kinetics (pure 1.0) (pure 1.0) (pure ctx) [ctx] 0 0 0 0 (const True) (pure 0) (sig id) silence
        runSel ctx sel voiceFn =
          [ n | (_, n) <- queryOnsets (lineHarmony (pure 1.0) (kinOf ctx, sel) voiceFn
                                        [parseBP_E "[1 2 3 4]/4"]) (Arc 0 16) ]
        shifted line = [ fromIntegral m - 48 :: Double | bar <- line, m <- bar ]
        -- Dm | G | F | A, with a mode written on every bar
        dmBars = [ mkT Pt.D [0,3,7], mkT Pt.G [0,4,7], mkT Pt.F [0,4,7], mkT Pt.A [0,4,7] ]
        dmTriads = P.fromCadenceStates dmBars
        withModes ms = PC.ProgressionContext dmTriads dmTriads
                         (P.fromCadenceStates [ mkT nn ivs | (nn, ivs) <- ms ]) Nothing PC.FTriad
        aeolian = [0,2,3,5,7,8,10]
        dorian  = [0,2,3,5,7,9,10]
        pcsOf nn ivs = Set.fromList [ (Pt.unPitchClass (Pt.pitchClass nn) + i) `mod` 12 | i <- ivs ]

    it "a declared mode decides the walk: D aeolian passes from C to A through B-flat, D dorian through B" $ do
      let inD m = withModes (replicate 4 (Pt.D, m))
          beat4ofBar3 m = round (runSel (inD m) (rep (inD m) 1) fund !! 11) `mod` 12 :: Int
      isJust (declaredModeFor (inD aeolian)) `shouldBe` True
      isJust (declaredModeFor (inD dorian))  `shouldBe` True
      beat4ofBar3 aeolian `shouldBe` 10
      beat4ofBar3 dorian  `shouldBe` 11

    it "a declared mode travels with its bar under a reordered selection" $ do
      -- only the F bar is written in dorian; played G | F | A | Dm, the F
      -- bar still passes from C to A through B, where its neighbour's
      -- aeolian would give B-flat
      let ms  = [ (Pt.D, aeolian), (Pt.D, aeolian), (Pt.D, dorian), (Pt.D, aeolian) ]
          ctx = withModes ms
          order = [1, 2, 3, 0]
          performed = P.fromCadenceStates [ dmBars !! i | i <- order ]
          palettes  = [ uncurry pcsOf (ms !! i) | i <- order ]
          line = runSel ctx (warp "[2 3 4 1]/4") fund
      line `shouldBe` shifted (walkLineDynWith (Just palettes) Nothing fund performed)
      round (line !! 7) `mod` 12 `shouldBe` (11 :: Int)

    it "a derived mode is left to the analysis of the bars as performed" $ do
      let ctx = chordscale (PC.fromProgression testProgression)
          stored = foldr (:) [] (P.unProgression testProgression)
          perf is = P.fromCadenceStates [ stored !! i | i <- is ]
      declaredModeFor ctx `shouldBe` Nothing
      runSel ctx (rep ctx 1) fund `shouldBe` shifted (walkLine fund testProgression)
      take 16 (runSel ctx (warp "[1 2 1 3]/4") fund) `shouldBe` shifted (walkLine fund (perf [0, 1, 0, 2]))
      runSel ctx (warp "[3 1 4 2]/4") root `shouldBe` shifted (walkLine root (perf [2, 0, 3, 1]))

    it "a derived mode on a jazz context is left to the analysis too" $ do
      let prog13 = P.fromCadenceStates
            [ mkT Pt.C [0,2,4,9,10], mkT Pt.C [0,2,4,9,10]
            , mkT Pt.F [0,2,4,9,10], mkT Pt.G [0,2,5,9,10] ]
          ctx = chordscale ((PC.fromProgression prog13) { PC.pcFamily = PC.FJazz })
          stored = foldr (:) [] (P.unProgression prog13)
          vocabOf cs = J.anchoredBassVocab [ Pt.unPitchClass iv | iv <- H.cadenceIntervals (H.stateCadence cs) ]
          perf = [ stored !! i | i <- [2, 0, 3, 1] ]
      declaredModeFor ctx `shouldBe` Nothing
      runSel ctx (warp "[3 1 4 2]/4") root
        `shouldBe` shifted (walkLineJ root (P.fromCadenceStates perf) (map vocabOf perf))

    it "inKey declares its mode only where the lone tonic triad would not derive it" $ do
      -- The analysis hears a lone D major triad as D major, a lone D minor
      -- triad as D dorian, and a lone diminished triad as the ii of a minor
      -- key in its harmonic form: D locrian with a natural sixth.
      [ (m, isJust (declaredModeFor (inKey Pt.D m)))
        | m <- [ "major", "dorian", "locrian", "minor", "harmonic minor", "melodic minor"
               , "phrygian", "lydian", "mixolydian" ] ]
        `shouldBe`
        [ ("major", False), ("dorian", False), ("locrian", True), ("minor", True)
        , ("harmonic minor", True), ("melodic minor", True)
        , ("phrygian", True), ("lydian", True), ("mixolydian", True) ]
      declaredModeFor (inKey Pt.D "minor") `shouldBe` Just [pcsOf Pt.D aeolian]
      declaredModeFor (inKey Pt.D "harmonic minor") `shouldBe` Just [pcsOf Pt.D [0,2,3,5,7,8,11]]
