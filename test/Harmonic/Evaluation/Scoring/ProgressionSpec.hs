-- |
-- Module      : Harmonic.Evaluation.Scoring.ProgressionSpec
-- Description : Whole-progression scoring validation
--
-- Tests the composable score record produced by 'scoreProgression':
--   * Per-component normalisations land in [0, 1]
--   * Hand-crafted "perfect" progressions score near 1.0 on relevant axes
--   * Total scores honour the supplied weight blend
--   * Mode-validity reads the modeLayer cardinality of a strata walk's
--     context and passes every context without provenance
--   * genE's divergence and layer blend, and the jazz and online
--     cadence-favourability paths

module Harmonic.Evaluation.Scoring.ProgressionSpec (spec) where

import           Test.Hspec
import qualified Data.Sequence as Seq
import qualified Data.Map.Strict as Map
import qualified Data.Text as T

import qualified Harmonic.Rules.Types.Harmony as H
import Harmonic.Rules.Types.Pitch (NoteName(C), mkPitchClass, flat)
import qualified Harmonic.Rules.Types.Scale as Sc
import qualified Harmonic.Rules.Types.Progression as Prog
import qualified Harmonic.Rules.Types.ProgressionContext as PC
import           Harmonic.Evaluation.Scoring.Progression

-- |Build a triad-only ProgressionContext from a list of (rootName, intervals).
mkTriadCtx :: [(String, [Int])] -> PC.ProgressionContext
mkTriadCtx cs =
  let cadStates = [ H.initCadenceState 0 r ints | (r, ints) <- cs ]
      prog      = Prog.Progression (Seq.fromList cadStates)
  in PC.fromProgression prog

-- |A context of bars given as (bass pitch class, bass-relative intervals),
-- so the same progression can be set in every key.
mkPcCtx :: [(Int, [Int])] -> PC.ProgressionContext
mkPcCtx bars = PC.fromProgression $ Prog.fromCadenceStates
  [ H.mkCadenceStatePCs (flat (mkPitchClass b)) H.Unison ivs | (b, ivs) <- bars ]

transposed :: Int -> [(Int, [Int])] -> PC.ProgressionContext
transposed k bars = mkPcCtx [ (b + k, ivs) | (b, ivs) <- bars ]

-- |A polytonal context from per-bar (foundation, partner, partner) bars,
-- each given as (root pitch class, root-relative intervals).
mkPolyCtx :: [((Int, [Int]), (Int, [Int]), (Int, [Int]))] -> PC.ProgressionContext
mkPolyCtx bars =
  let lay sel = Prog.fromCadenceStates
        [ H.mkCadenceStatePCs (flat (mkPitchClass b)) H.Unison ivs | (b, ivs) <- map sel bars ]
  in PC.ProgressionContext
       { PC.triadLayer   = lay (\(t, _, _) -> t)
       , PC.strataLayer  = lay (\(_, x, _) -> x)
       , PC.modeLayer    = lay (\(_, _, y) -> y)
       , PC.pcProvenance = Nothing
       , PC.pcFamily     = PC.FPoly
       }

spec :: Spec
spec = do

  describe "scoreProgression: range invariants" $ do
    it "all components land in [0, 1]" $ do
      let pc = mkTriadCtx [ ("C", [0,4,7]), ("F", [0,4,7])
                          , ("G", [0,4,7]), ("C", [0,4,7]) ]
          s  = scoreProgression pc
      psRootMotion   s `shouldSatisfy` (\x -> x >= 0 && x <= 1)
      psVoiceLeading s `shouldSatisfy` (\x -> x >= 0 && x <= 1)
      psCadenceFav   s `shouldSatisfy` (\x -> x >= 0 && x <= 1)
      psModeValidity s `shouldSatisfy` (\x -> x >= 0 && x <= 1)

    it "psCadenceFav defaults to 0 in offline computation" $ do
      let pc = mkTriadCtx [ ("C", [0,4,7]), ("F", [0,4,7]) ]
      psCadenceFav (scoreProgression pc) `shouldBe` 0.0

  describe "psRootMotion" $ do
    it "cyclic C → G (P5 / P4 wrap) scores 1.0" $ do
      -- C→G is P5 (+7); the cyclic wrap G→C is P4 (-7 mod 12 = 5). Both
      -- have interval class 5 → rootMotionScore 1 each → avg 1 → normalised
      -- (6 - 1) / 5 = 1.0.
      let pc = mkTriadCtx [ ("C", [0,4,7]), ("G", [0,4,7]) ]
      psRootMotion (scoreProgression pc) `shouldBe` 1.0

    it "all tritone motion scores 0.0 (worst)" $ do
      let pc = mkTriadCtx [ ("C", [0,4,7]), ("F#", [0,4,7])
                          , ("C", [0,4,7]), ("F#", [0,4,7]) ]
      psRootMotion (scoreProgression pc) `shouldBe` 0.0

    it "a single bar has no edge to measure and scores a neutral 0.5" $ do
      let pc = mkTriadCtx [ ("C", [0,4,7]) ]
      psRootMotion (scoreProgression pc) `shouldBe` 0.5

    it "a change of inversion over a held root is no root motion" $ do
      -- C major, C over E, C over G: one root throughout
      let inversions = mkPcCtx [ (0, [0,4,7]), (4, [0,3,8]), (7, [0,5,9]) ]
          held       = mkPcCtx [ (0, [0,4,7]), (0, [0,4,7]), (0, [0,4,7]) ]
      psRootMotion (scoreProgression inversions) `shouldBe` psRootMotion (scoreProgression held)
      psRootMotion (scoreProgression inversions) `shouldSatisfy` (\x -> abs (x - 0.8) < 1e-9)

    it "the jazz family is measured on its notated bass" $ do
      -- the same three bars as changes over C, E and G: a third, a third
      -- and a fourth of bass motion
      let slashes = (mkPcCtx [ (0, [0,4,7]), (4, [0,3,8]), (7, [0,5,9]) ]) { PC.pcFamily = PC.FJazz }
      psRootMotion (scoreProgression slashes) `shouldSatisfy` (\x -> abs (x - 0.6) < 1e-9)

  describe "psVoiceLeading" $ do
    it "non-negative for any progression" $ do
      let pc = mkTriadCtx [ ("C", [0,4,7]), ("F", [0,4,7]) ]
      psVoiceLeading (scoreProgression pc) `shouldSatisfy` (>= 0)

    it "C major to A major costs 2 an edge: a semitone, a tone and a held note" $ do
      -- C E G to C# E A moves 1 + 0 + 2, less 1 for two voices stepping;
      -- 2 an edge on anchors of 1.0 and 4.5 scores 2.5 / 3.5
      let pc = mkTriadCtx [ ("C", [0,4,7]), ("A", [0,4,7]) ]
      psVoiceLeading (scoreProgression pc) `shouldSatisfy` (\x -> abs (x - 2.5 / 3.5) < 1e-9)

    it "tonic to dominant connects by step in every key" $ do
      -- C E G to B D G: the octave from C would pair the voices as three
      -- upward leaps; the connection that is there costs 2
      let oneFive = [ (0, [0,4,7]), (7, [0,4,7]) ]
      map (\k -> psVoiceLeading (scoreProgression (transposed k oneFive))) [0 .. 11]
        `shouldSatisfy` all (\x -> abs (x - 2.5 / 3.5) < 1e-9)

    it "a bar with no tones makes no edge: it is not the smoothest connection there is" $ do
      let triad b  = H.mkCadenceStatePCs (flat (mkPitchClass b)) H.Unison [0,4,7]
          rest     = H.CadenceState (H.Cadence "" H.Unison []) (flat (mkPitchClass 0)) H.FlatSpelling
          ctx      = PC.fromProgression . Prog.fromCadenceStates
          sounding = ctx [triad 0, triad 9]
          withRest = ctx [triad 0, rest, triad 9]
      psVoiceLeading (scoreProgression withRest) `shouldBe` psVoiceLeading (scoreProgression sounding)
      psVoiceLeading (scoreProgression (ctx [triad 0, rest])) `shouldBe` 0.5

    it "a progression scores the same in every key" $ do
      let turnaround = [ (0, [0,4,7]), (9, [0,3,7]), (5, [0,4,7]), (7, [0,4,7]) ]
          sevenths   = [ (2, [0,3,7,10]), (7, [0,4,7,10]), (0, [0,4,7,11]), (9, [0,4,7,10]) ]
          mixed      = [ (0, [0,4,7]), (4, [0,3,8]), (5, [0,4,7,9]), (7, [0,5,7]) ]
      mapM_ (\bars ->
               map (\k -> scoreProgression (transposed k bars)) [1 .. 11]
                 `shouldSatisfy` all (== scoreProgression (mkPcCtx bars)))
            [turnaround, sevenths, mixed]

    it "a single bar has no edge to measure and scores a neutral 0.5" $ do
      let pc = mkTriadCtx [ ("C", [0,4,7]) ]
      psVoiceLeading (scoreProgression pc) `shouldBe` 0.5

    it "smooth beats jagged" $ do
      -- major triads a tritone apart share no tone and none lies a step
      -- away; a minor third apart they share one and the others move by step
      let smooth = mkTriadCtx [ ("C", [0,4,7]), ("A", [0,4,7]) ]
          jagged = mkTriadCtx [ ("C", [0,4,7]), ("F#", [0,4,7]) ]
      psVoiceLeading (scoreProgression smooth)
        `shouldSatisfy` (> psVoiceLeading (scoreProgression jagged))

  describe "psModeValidity" $ do
    it "legacy (Nothing provenance) scores 1.0 unconditionally" $ do
      let pc = mkTriadCtx [ ("C", [0,4,7]), ("F", [0,4,7]) ]
      PC.pcProvenance pc `shouldBe` Nothing
      psModeValidity (scoreProgression pc) `shouldBe` 1.0

    it "a strata walk's context scores the share of its mode bars that hold seven tones" $ do
      let major    = [0,2,4,5,7,9,11]
          sixTones = [0,2,4,5,7,9]
          modeBars = Prog.fromCadenceStates
            [ H.mkCadenceStatePCs C H.Unison ivs | ivs <- [major, major, sixTones, major] ]
          base = mkTriadCtx [ ("C", [0,4,7]), ("F", [0,4,7]), ("G", [0,4,7]), ("C", [0,4,7]) ]
          walked = base { PC.modeLayer = modeBars
                        , PC.pcProvenance = Just (Seq.replicate 4 (Sc.Tristrata Sc.I Sc.V Sc.X, Sc.I))
                        , PC.pcFamily = PC.FStrata }
      psModeValidity (scoreProgression walked) `shouldBe` 0.75
      psModeValidity (scoreProgression walked { PC.pcProvenance = Nothing }) `shouldBe` 1.0

  describe "polyDivergence" $ do
    let major r = (r, [0,4,7])

    it "three major triads a major third apart diverge fully" $
      -- C, E and Ab: roots spread to the maximum (4 + 4 + 4), and the
      -- partners E and Ab share one tone, so the shape is base-anchored
      polyDivergence (mkPolyCtx [(major 0, major 4, major 8)]) `shouldBe` 1.0

    it "two roots on one pitch class and the third a tritone away also spread fully" $
      polyDivergence (mkPolyCtx [(major 0, major 0, major 6)]) `shouldBe` 1.0

    it "partners sharing a dyad near the foundation's root diverge a third" $
      -- C major under C major and E minor: the partners share E and G (the
      -- common-dyad shape, geometry 0); roots C, C, E spread 0 + 4 + 4 of 12
      polyDivergence (mkPolyCtx [(major 0, major 0, (4, [0,3,7]))])
        `shouldSatisfy` (\x -> abs (x - 1 / 3) < 1e-9)

    it "stays within [0, 1] for every placement of three major triads" $
      [ d | a <- [0 .. 11], b <- [0 .. 11], c <- [0 .. 11]
          , let d = polyDivergence (mkPolyCtx [(major a, major b, major c)])
          , d < 0 || d > 1 ] `shouldBe` []

    it "divergence carries its weight of the ranking and the layers blend half, quarter, quarter" $ do
      let pc = mkPolyCtx [ (major 0, major 4, major 8), (major 7, major 2, (9, [0,3,7])) ]
          py = scorePoly defaultWeightsOffline pc
          tot = totalScore defaultWeightsOffline
          w = polyDivergenceWeight
      pyQuality py `shouldSatisfy`
        (\q -> abs (q - (0.5 * tot (pyT py) + 0.25 * tot (pyS py) + 0.25 * tot (pyM py))) < 1e-9)
      pyTotal py `shouldSatisfy`
        (\x -> abs (x - ((1 - w) * pyQuality py + w * pyDivergence py)) < 1e-9)

  describe "jazz and online cadence favourability" $ do
    let bar b ivs = H.mkCadenceStatePCs (flat (mkPitchClass b)) H.Unison ivs

    it "a jazz bar keys under its jazz name, a set outside the vocabulary under its own" $ do
      jazzChangeKey (bar 2 [0,3,7,10]) `shouldBe` "( pedal -> m7 )"
      jazzChangeKey (bar 0 [0,1,2]) `shouldBe` T.pack (show (H.stateCadence (bar 0 [0,1,2])))

    it "jazz keys score through the same cyclic per-edge mean" $ do
      let ii = "( pedal -> m7 )"
          v  = "( asc 5 -> 7 )"
          srcMap = Map.fromList [ (ii, [(v, 3.0), ("( pedal -> maj7 )", 1.0)]), (v, [(ii, 1.0)]) ]
      -- ii to V: present, a quarter of ii's weight short of full share (0.875);
      -- V back to ii: the sole edge (1.0)
      cadenceFavFromKeys srcMap [ii, v] ii `shouldBe` (0.875 + 1.0) / 2

    it "the online path scores what the source returns, as the pure map does" $ do
      let c0 = H.initCadenceState 0 "C" [0,4,7]
          c1 = H.initCadenceState 5 "F" [0,4,7]
          back = H.stateCadence (H.initCadenceState (-5) "C" [0,4,7])
          prog = Prog.fromCadenceStates [c0, c1]
          source k
            | k == T.pack (show (H.stateCadence c0)) = pure [(H.stateCadence c1, 1.0)]
            | k == T.pack (show (H.stateCadence c1)) = pure [(back, 1.0)]
            | otherwise = pure []
      cf <- computeCadenceFav source prog
      cf `shouldBe` 1.0
      psCadenceFav <$> scoreProgressionOnline source (PC.fromProgression prog) `shouldReturn` 1.0

  describe "totalScore: weight blending" $ do
    it "equal weights produce arithmetic mean of components" $ do
      let s = ProgressionScore 1.0 0.5 0.0 0.5
          w = ProgressionScoreWeights 0.25 0.25 0.25 0.25
      totalScore w s `shouldBe` 0.5

    it "defaultWeights gives cadence-favourability (0.5) the dominant share" $ do
      wCadenceFav defaultWeights `shouldBe` 0.5
      wRootMotion defaultWeights `shouldBe` 0.25

    it "mode validity carries no weight — it is a viability gate, not a score axis" $ do
      wModeValidity defaultWeights `shouldBe` 0.0
      wModeValidity defaultWeightsOffline `shouldBe` 0.0

    it "defaultWeightsOffline zeroes the cadence component" $ do
      wCadenceFav defaultWeightsOffline `shouldBe` 0.0

    it "defaultWeightsOffline renormalises the three remaining components" $ do
      let totalWeight =
              wRootMotion   defaultWeightsOffline
            + wVoiceLeading defaultWeightsOffline
            + wCadenceFav   defaultWeightsOffline
            + wModeValidity defaultWeightsOffline
      totalWeight `shouldSatisfy` (\x -> abs (x - 1.0) < 1e-9)

    it "online defaultWeights sum to 1.0" $ do
      let totalWeight =
              wRootMotion   defaultWeights
            + wVoiceLeading defaultWeights
            + wCadenceFav   defaultWeights
            + wModeValidity defaultWeights
      totalWeight `shouldSatisfy` (\x -> abs (x - 1.0) < 1e-9)

  describe "cadenceFavFromMap — per-source-prior aggregation" $ do
    -- A 'Cadence' shows as @(movement -> functionality)@ — root note is
    -- intentionally absent (the DB is pitch-agnostic). Test fixtures vary
    -- movement and/or chord quality so cadences have distinct show keys.
    let mkProg :: [(Int, String, [Int])] -> Prog.Progression
        mkProg cs =
          let states = [ H.initCadenceState m r ints | (m, r, ints) <- cs ]
          in Prog.Progression (Seq.fromList states)

        cadOf :: Int -> String -> [Int] -> H.Cadence
        cadOf m r ints = H.stateCadence (H.initCadenceState m r ints)

        -- Three distinguishable cadences via (movement, quality) variation:
        --   alpha = (Unison, maj)
        --   beta  = (asc 5,  maj)   -- different movement
        --   gamma = (Unison, min)   -- different functionality
        alphaSig = (0, "C", [0,4,7])
        betaSig  = (5, "C", [0,4,7])
        gammaSig = (0, "C", [0,3,7])
        cAlpha = (\(m, r, i) -> cadOf m r i) alphaSig
        cBeta  = (\(m, r, i) -> cadOf m r i) betaSig
        cGamma = (\(m, r, i) -> cadOf m r i) gammaSig

    it "test fixtures have distinct show keys" $ do
      -- Sanity check: if this fails, the other tests in the block can't be
      -- trusted.
      show cAlpha `shouldNotBe` show cBeta
      show cAlpha `shouldNotBe` show cGamma
      show cBeta  `shouldNotBe` show cGamma

    it "empty map → score 0 (no transitions known anywhere)" $ do
      let prog = mkProg [alphaSig, betaSig, gammaSig]
      cadenceFavFromMap Map.empty prog `shouldBe` 0.0

    it "a single bar has no edge to look up and scores a neutral 0.5" $ do
      let prog = mkProg [alphaSig]
      cadenceFavFromMap Map.empty prog `shouldBe` 0.5

    it "two-bar progression with sole-edge match → score 1.0 (perfect share at presence+full)" $ do
      -- Hybrid: each edge present + share 1/1 → 0.5 + 0.5 = 1.0. Mean = 1.0.
      let prog = mkProg [alphaSig, betaSig]
          srcMap = Map.fromList
            [ (T.pack (show cAlpha), [(T.pack (show cBeta),  1.0)])
            , (T.pack (show cBeta),  [(T.pack (show cAlpha), 1.0)])
            ]
      cadenceFavFromMap srcMap prog `shouldBe` 1.0

    it "a hand-built 4-note chain scores identically to its triad walk shadow" $ do
      -- Same alpha/beta walk, but each bar carries maj7 (triad + added 11)
      -- as hand-built lead' material carries. walkTriadCadence must project the keys back to the
      -- plain maj cadences — otherwise the map misses and the score is 0.
      let extend4 (m, r, ints) =
            let base = H.initCadenceState m r ints
                cad  = H.stateCadence base
                cad4 = cad { H.cadenceFunctionality = "maj7"
                           , H.cadenceIntervals = map mkPitchClass (ints ++ [11]) }
            in base { H.stateCadence = cad4 }
          extendedProg = Prog.Progression (Seq.fromList (map extend4 [alphaSig, betaSig]))
          triadProg = mkProg [alphaSig, betaSig]
          srcMap = Map.fromList
            [ (T.pack (show cAlpha), [(T.pack (show cBeta),  1.0)])
            , (T.pack (show cBeta),  [(T.pack (show cAlpha), 1.0)])
            ]
      cadenceFavFromMap srcMap extendedProg
        `shouldBe` cadenceFavFromMap srcMap triadProg
      cadenceFavFromMap srcMap extendedProg `shouldBe` 1.0

    it "the loop closes on the motion that really returns to bar 1, not on the cue's own movement" $ do
      -- C major (a cue, stored as a pedal) then F major, reached up a
      -- fourth. The loop returns F to C: down a fourth.
      let prog    = mkProg [(0, "C", [0,4,7]), (5, "F", [0,4,7])]
          cue     = T.pack (show (cadOf 0 "C" [0,4,7]))
          toF     = T.pack (show (cadOf 5 "F" [0,4,7]))
          closing = T.pack (show (cadOf (-5) "C" [0,4,7]))
          withReturn dst = Map.fromList [ (cue, [(toF, 1.0)]), (toF, [(dst, 1.0)]) ]
      closing `shouldBe` "( desc 5 -> maj )"
      cadenceFavFromMap (withReturn closing) prog `shouldBe` 1.0
      -- a map that knows only F to a held C major scores the closing edge 0
      cadenceFavFromMap (withReturn cue) prog `shouldBe` 0.5

    it "an inverted last bar closes by its root" $ do
      -- C major then C over E: the root never moves, so the loop closes on a pedal
      let cOverE = H.CadenceState (H.Cadence "maj_1stInv" H.Unison (map mkPitchClass [0,3,8]))
                                  (flat (mkPitchClass 4)) H.FlatSpelling
          prog   = Prog.fromCadenceStates [H.initCadenceState 0 "C" [0,4,7], cOverE]
          cue    = T.pack (show (cadOf 0 "C" [0,4,7]))
          inv    = "( pedal -> maj_1stInv )"
      cadenceFavFromMap (Map.fromList [ (cue, [(inv, 1.0)]), (inv, [(cue, 1.0)]) ]) prog
        `shouldBe` 1.0

    it "edge with no matching destination → contributes 0" $ do
      -- alpha→beta edge, but the map only has alpha→gamma. beta→alpha wraps
      -- back; map empty there.
      let prog = mkProg [alphaSig, betaSig]
          srcMap = Map.fromList
            [ (T.pack (show cAlpha), [(T.pack (show cGamma), 5.0)])    -- alpha→gamma, not alpha→beta
            ]
      -- Edge 1 (α→β): 0/5 = 0. Edge 2 (β→α): β not in map → 0. Mean = 0.
      cadenceFavFromMap srcMap prog `shouldBe` 0.0

    it "partial coverage averages correctly" $ do
      -- α→β (matched, single edge, weight 3 of total 3 → 0.5 + 0.5 = 1.0).
      -- β→α (unknown source → 0).
      -- Mean of [1, 0] = 0.5.
      let prog = mkProg [alphaSig, betaSig]
          srcMap = Map.fromList
            [ (T.pack (show cAlpha), [(T.pack (show cBeta), 3.0)])
            ]
      cadenceFavFromMap srcMap prog `shouldBe` 0.5

    it "multi-destination source gives presence + share-weighted bonus" $ do
      -- α→β: present, share 3/10 = 0.3 → 0.5 + 0.5*0.3 = 0.65.
      -- β→α: present, share 1/1 = 1.0 → 0.5 + 0.5*1.0 = 1.0.
      -- Mean = (0.65 + 1.0) / 2 = 0.825.
      let prog = mkProg [alphaSig, betaSig]
          srcMap = Map.fromList
            [ (T.pack (show cAlpha), [(T.pack (show cBeta), 3.0), (T.pack (show cGamma), 7.0)])
            , (T.pack (show cBeta),  [(T.pack (show cAlpha), 1.0)])
            ]
      let result = cadenceFavFromMap srcMap prog
      result `shouldSatisfy` (\x -> abs (x - 0.825) < 1e-9)

    it "zero total weight under blend → contributes 0 (no division by zero)" $ do
      let prog = mkProg [alphaSig, betaSig]
          srcMap = Map.fromList
            [ (T.pack (show cAlpha), [(T.pack (show cBeta),  0.0)])    -- present but zeroed
            , (T.pack (show cBeta),  [(T.pack (show cAlpha), 0.0)])
            ]
      cadenceFavFromMap srcMap prog `shouldBe` 0.0
