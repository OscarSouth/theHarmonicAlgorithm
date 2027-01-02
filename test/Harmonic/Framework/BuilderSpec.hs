-- |
-- Module      : Harmonic.Framework.BuilderSpec
-- Description : Tests for the Builder generation engine
--
-- Validates the Builder:
--   * HarmonicContext: CSF R constraint structures
--   * Filter parsing integration (validates parsed pitch-class sets)
--
-- The filter notation uses the legacy Overtone.hs system:
--   * "*" = wildcard (match all)
--   * "1#" = G major (1 sharp), "2b" = Bb major (2 flats)
--   * "c", "eb", "f#" = specific pitch classes
--   * "2#" = D major (2 sharps)
--
-- Generation runs offline (seek "none"): no test needs Neo4j.

module Harmonic.Framework.BuilderSpec (spec) where

import Test.Hspec
import Test.Hspec.QuickCheck
import Test.QuickCheck

import qualified Data.Text as T
import Data.Text (Text)
import Data.List (isInfixOf, sort)

import Harmonic.Framework.Builder (HarmonicContext(..), Drift(..), hcOvertones, hcKey, hcRoots, hcPedal, hcTristrata, dissonant, consonant, invSkip, harmonicContext, parseComposersWithOrder, makePortmanteau, extractByPosition, takeFromBeginning, takeFromEnd, takeFromMiddle, GenConfig(..), GenMode(..), Verbosity(..), defaultGenConfig, gen, gen', gen'', genGrid, genGrid', genGrid'', genFrom, cue, len, seek, entropy, tonal, hContext, genSilent, genE, genP, attempt, genJ, genJ', genJ'', steer, execGenConfig, freezeCue, cueEscape)
import Harmonic.Framework.Builder.Core (applyDriftFilter, applyPedalFilter, matchesContextWithTarget, tonalStartCue, rootPositionCue, directionViolations, triadToCadenceFrom, arrivalPitches, memoised, crossOff)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Harmonic.Framework.Builder.Types (parseContextOnce, keySpellingOf, ParsedContext(..))
import Harmonic.Framework.Builder.Diagnostics (renderCandidate)
import Harmonic.Evaluation.Scoring.Dissonance (dissonanceScore)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Harmonic.Rules.Constraints.Filter (parseOvertones, parseKey, parseFunds)
import qualified Harmonic.Rules.Types.Harmony as H
import qualified Harmonic.Rules.Types.Pitch as P
import qualified Harmonic.Rules.Types.Progression as Prog
import qualified Harmonic.Rules.Types.ProgressionContext as PC
import qualified Harmonic.Rules.Types.Scale as Sc
import Data.Foldable (toList)

-------------------------------------------------------------------------------
-- Tests
-------------------------------------------------------------------------------

-- The live per-candidate R filter with no bass target: what the walk
-- actually runs per candidate.
matchesLive :: HarmonicContext -> H.CadenceState -> H.Cadence -> Bool
matchesLive ctx = matchesContextWithTarget Nothing (parseContextOnce ctx)

spec :: Spec
spec = do
  describe "HarmonicContext" $ do
    
    describe "hContext" $ do
      it "has wildcard overtones filter" $ do
        _hcOvertones hContext `shouldBe` "*"
        -- Verify wildcard parses to all 12 pitch classes
        sort (parseOvertones $ _hcOvertones hContext) `shouldBe` [0..11]
      
      it "has wildcard key filter" $ do
        _hcKey hContext `shouldBe` "*"
        -- Verify wildcard parses to all 12 pitch classes
        sort (parseKey $ _hcKey hContext) `shouldBe` [0..11]
      
      it "has wildcard roots filter" $ do
        _hcRoots hContext `shouldBe` "*"
        -- Verify wildcard parses to all 12 pitch classes
        sort (parseFunds $ _hcRoots hContext) `shouldBe` [0..11]

    describe "show (the header's context line)" $ do
      it "names a tristrata lock, and says nothing of it when there is none" $ do
        show (hcTristrata "5" hContext) `shouldBe` "overtones * | key * | roots * | tristrata 5"
        show hContext `shouldBe` "overtones * | key * | roots *"

    describe "harmonicContext smart constructor" $ do
      -- Overtone series filtering (pitch class sets)
      it "creates context with note name overtones (C overtone series)" $ do
        let ctx = harmonicContext "c" "*" "*"
        _hcOvertones ctx `shouldBe` "c"
        -- Verify parsed pitch classes: C overtones = [0,4,7] (C, E, G)
        sort (parseOvertones $ _hcOvertones ctx) `shouldBe` [0, 4, 7]

      it "creates context with multiple note overtones" $ do
        let ctx = harmonicContext "D A D F A Ab" "*" "*"
        _hcOvertones ctx `shouldBe` "D A D F A Ab"
        -- Verify parsed pitch classes (3 partials per note, merged and deduped):
        -- D: 2,9,6; A: 9,4,1; F: 5,0,9; Ab: 8,3,0
        let pcs = sort $ parseOvertones $ _hcOvertones ctx
        sort pcs `shouldBe` [0, 1, 2, 3, 4, 5, 6, 8, 9]
      
      -- Key filtering (key signatures)
      it "creates context with sharp key (1# = G major)" $ do
        let ctx = harmonicContext "*" "1#" "*"
        _hcKey ctx `shouldBe` "1#"
        -- Verify parsed pitch classes: G major = [0,2,4,6,7,9,11]
        sort (parseKey $ _hcKey ctx) `shouldBe` [0, 2, 4, 6, 7, 9, 11]
      
      it "creates context with flat key (2b = Bb major)" $ do
        let ctx = harmonicContext "*" "2b" "*"
        _hcKey ctx `shouldBe` "2b"
        -- Verify parsed pitch classes: Bb major = [0,2,3,5,7,9,10]
        sort (parseKey $ _hcKey ctx) `shouldBe` [0, 2, 3, 5, 7, 9, 10]
      
      it "creates context with double sharp key (2# = D major)" $ do
        let ctx = harmonicContext "*" "2#" "*"
        _hcKey ctx `shouldBe` "2#"
        -- Verify parsed pitch classes: D major = [1,2,4,6,7,9,11]
        sort (parseKey $ _hcKey ctx) `shouldBe` [1, 2, 4, 6, 7, 9, 11]
      
      -- Root motion filtering
      it "creates context with specified roots (1# = G-based motion)" $ do
        let ctx = harmonicContext "*" "*" "1#"
        _hcRoots ctx `shouldBe` "1#"
        -- Verify parsed pitch classes: G major scale roots
        sort (parseFunds $ _hcRoots ctx) `shouldBe` [0, 2, 4, 6, 7, 9, 11]
      
      it "creates context with double sharp roots" $ do
        let ctx = harmonicContext "*" "*" "2#"
        _hcRoots ctx `shouldBe` "2#"
        -- Verify parsed pitch classes: D major scale roots
        sort (parseFunds $ _hcRoots ctx) `shouldBe` [1, 2, 4, 6, 7, 9, 11]
      
      -- Combined filters (as used in live performance)
      it "allows combining all three filters (live example)" $ do
        -- From liveArchives/perform/state.tidal
        let ctx = harmonicContext "*" "1#" "G B D"
        _hcOvertones ctx `shouldBe` "*"
        _hcKey ctx `shouldBe` "1#"
        _hcRoots ctx `shouldBe` "G B D"
        -- Verify parsed: wildcard overtones = all, key/roots = G major
        sort (parseOvertones $ _hcOvertones ctx) `shouldBe` [0..11]
        sort (parseKey $ _hcKey ctx) `shouldBe` [0, 2, 4, 6, 7, 9, 11]
        sort (parseFunds $ _hcRoots ctx) `shouldBe` [2, 7, 11]
      
      it "allows overtones with wildcard key and roots" $ do
        -- From liveArchives/explore/1.tidal
        let ctx = harmonicContext "*" "*" "2#"
        _hcOvertones ctx `shouldBe` "*"
        _hcKey ctx `shouldBe` "*"
        _hcRoots ctx `shouldBe` "2#"
        -- Verify parsed: wildcard overtones/key = all, roots = D major
        sort (parseOvertones $ _hcOvertones ctx) `shouldBe` [0..11]
        sort (parseKey $ _hcKey ctx) `shouldBe` [0..11]
        sort (parseFunds $ _hcRoots ctx) `shouldBe` [1, 2, 4, 6, 7, 9, 11]

  describe "Wildcard matching" $ do
    
    describe "wildcard spellings parse to every pitch class" $ do
      it "\"*\" is wildcard" $ do
        -- Test through context behavior
        let ctx = harmonicContext "*" "*" "*"
        _hcOvertones ctx `shouldBe` "*"
        -- Verify wildcards parse to all pitch classes
        sort (parseOvertones $ _hcOvertones ctx) `shouldBe` [0..11]
      
      it "\"all\" is equivalent to wildcard in legacy notation" $ do
        -- Legacy Overtone.hs: ["*","all","chr"]?? [0..11]
        let ctx = harmonicContext "all" "*" "*"
        _hcOvertones ctx `shouldBe` "all"
        -- Verify "all" parses to all pitch classes
        sort (parseOvertones $ _hcOvertones ctx) `shouldBe` [0..11]
      
      it "\"chr\" (chromatic) is equivalent to wildcard in legacy notation" $ do
        let ctx = harmonicContext "chr" "*" "*"
        _hcOvertones ctx `shouldBe` "chr"
        -- Verify "chr" parses to all pitch classes
        sort (parseOvertones $ _hcOvertones ctx) `shouldBe` [0..11]
      
      it "empty string is not treated as wildcard" $ do
        -- Empty string should be preserved, not converted to "*"
        let ctx = harmonicContext "" "1#" ""
        _hcOvertones ctx `shouldBe` ""
        _hcRoots ctx `shouldBe` ""
        -- Empty string parses to empty list
        parseOvertones (_hcOvertones ctx) `shouldBe` []
        parseFunds (_hcRoots ctx) `shouldBe` []

  describe "Key Filter (live per-candidate path)" $ do
    -- These pin matchesContextWithTarget — THE filter the generator runs —
    -- with no bass target.

    describe "rejects chords with pitches outside key filter" $ do
      it "E major chord rejected by D major key (contains G#)" $ do
        let context = harmonicContext "*" "2#" "*"  -- D major [1,2,4,6,7,9,11]
            -- E major: root E (4), intervals [0,4,7] → absolute [4,8,11]
            -- 8 (G#) is NOT in D major
            emajCadence = H.Cadence "maj" (H.Asc (P.mkPitchClass 4)) [P.mkPitchClass 0, P.mkPitchClass 4, P.mkPitchClass 7]
            -- Create a dummy CadenceState starting from C (root 0) for testing
            dummyState = H.CadenceState (H.Cadence "maj" H.Unison [P.mkPitchClass 0, P.mkPitchClass 4, P.mkPitchClass 7]) P.C H.FlatSpelling
        matchesLive context dummyState emajCadence `shouldBe` False

      it "Bb major chord rejected by D major key (contains Bb and F)" $ do
        let context = harmonicContext "*" "2#" "*"  -- D major [1,2,4,6,7,9,11]
            -- Bb major: root Bb (10), intervals [0,4,7] → absolute [10,2,5]
            -- 10 (Bb) and 5 (F) are NOT in D major
            bbmajCadence = H.Cadence "maj" (H.Asc (P.mkPitchClass 10)) [P.mkPitchClass 0, P.mkPitchClass 4, P.mkPitchClass 7]
            dummyState = H.CadenceState (H.Cadence "maj" H.Unison [P.mkPitchClass 0, P.mkPitchClass 4, P.mkPitchClass 7]) P.C H.FlatSpelling
        matchesLive context dummyState bbmajCadence `shouldBe` False

      it "F# major chord rejected by C major key (contains F#, A# and C#)" $ do
        let context = harmonicContext "*" "0#" "*"  -- C major [0,2,4,5,7,9,11]
            -- F# major: root F# (6), intervals [0,4,7] → absolute [6,10,1]
            -- none of 6 (F#), 10 (A#), 1 (C#) is in C major
            fsharpmajCadence = H.Cadence "maj" (H.Asc (P.mkPitchClass 6)) [P.mkPitchClass 0, P.mkPitchClass 4, P.mkPitchClass 7]
            dummyState = H.CadenceState (H.Cadence "maj" H.Unison [P.mkPitchClass 0, P.mkPitchClass 4, P.mkPitchClass 7]) P.C H.FlatSpelling
        matchesLive context dummyState fsharpmajCadence `shouldBe` False

    describe "accepts chords with all pitches in key filter" $ do
      it "D major chord accepted by D major key" $ do
        let context = harmonicContext "*" "2#" "*"  -- D major [1,2,4,6,7,9,11]
            -- D major: root D (2), intervals [0,4,7] → absolute [2,6,9]
            -- All in D major
            dmajCadence = H.Cadence "maj" (H.Asc (P.mkPitchClass 2)) [P.mkPitchClass 0, P.mkPitchClass 4, P.mkPitchClass 7]
            dummyState = H.CadenceState (H.Cadence "maj" H.Unison [P.mkPitchClass 0, P.mkPitchClass 4, P.mkPitchClass 7]) P.C H.FlatSpelling
        matchesLive context dummyState dmajCadence `shouldBe` True

      it "E minor chord accepted by D major key" $ do
        let context = harmonicContext "*" "2#" "*"  -- D major [1,2,4,6,7,9,11]
            -- E minor: root E (4), intervals [0,3,7] → absolute [4,7,11]
            -- All in D major
            eminCadence = H.Cadence "min" (H.Asc (P.mkPitchClass 4)) [P.mkPitchClass 0, P.mkPitchClass 3, P.mkPitchClass 7]
            dummyState = H.CadenceState (H.Cadence "maj" H.Unison [P.mkPitchClass 0, P.mkPitchClass 4, P.mkPitchClass 7]) P.C H.FlatSpelling
        matchesLive context dummyState eminCadence `shouldBe` True

      it "A major chord accepted by D major key" $ do
        let context = harmonicContext "*" "2#" "*"  -- D major [1,2,4,6,7,9,11]
            -- A major: root A (9), intervals [0,4,7] → absolute [9,1,4]
            -- All in D major (C# is 1, which is in D major)
            amajCadence = H.Cadence "maj" (H.Asc (P.mkPitchClass 9)) [P.mkPitchClass 0, P.mkPitchClass 4, P.mkPitchClass 7]
            dummyState = H.CadenceState (H.Cadence "maj" H.Unison [P.mkPitchClass 0, P.mkPitchClass 4, P.mkPitchClass 7]) P.C H.FlatSpelling
        matchesLive context dummyState amajCadence `shouldBe` True

      it "C major chord accepted by C major key" $ do
        let context = harmonicContext "*" "0#" "*"  -- C major [0,2,4,5,7,9,11]
            -- C major: root C (0), intervals [0,4,7] → absolute [0,4,7]
            -- All in C major
            cmajCadence = H.Cadence "maj" (H.Asc (P.mkPitchClass 0)) [P.mkPitchClass 0, P.mkPitchClass 4, P.mkPitchClass 7]
            dummyState = H.CadenceState (H.Cadence "maj" H.Unison [P.mkPitchClass 0, P.mkPitchClass 4, P.mkPitchClass 7]) P.C H.FlatSpelling
        matchesLive context dummyState cmajCadence `shouldBe` True

    describe "wildcard key accepts all chords" $ do
      it "E major accepted with wildcard key" $ do
        let context = harmonicContext "*" "*" "*"  -- No key filter
            emajCadence = H.Cadence "maj" (H.Asc (P.mkPitchClass 4)) [P.mkPitchClass 0, P.mkPitchClass 4, P.mkPitchClass 7]
            dummyState = H.CadenceState (H.Cadence "maj" H.Unison [P.mkPitchClass 0, P.mkPitchClass 4, P.mkPitchClass 7]) P.C H.FlatSpelling
        matchesLive context dummyState emajCadence `shouldBe` True

      it "Bb major accepted with wildcard key" $ do
        let context = harmonicContext "*" "*" "*"  -- No key filter
            bbmajCadence = H.Cadence "maj" (H.Asc (P.mkPitchClass 10)) [P.mkPitchClass 0, P.mkPitchClass 4, P.mkPitchClass 7]
            dummyState = H.CadenceState (H.Cadence "maj" H.Unison [P.mkPitchClass 0, P.mkPitchClass 4, P.mkPitchClass 7]) P.C H.FlatSpelling
        matchesLive context dummyState bbmajCadence `shouldBe` True

  describe "Roots (Bass Note) Filtering" $ do
    describe "rejects chords with bass notes not in allowed set" $ do
      it "C major rejected when only D bass allowed" $ do
        let context = harmonicContext "*" "*" "D"  -- Only D bass notes
            -- C major from D: movement desc 2, intervals [0,4,7] → absolute [0,4,7]
            -- Bass note is 0 (C), not allowed
            cmajCadence = H.Cadence "maj" (H.Desc (P.mkPitchClass 2)) [P.mkPitchClass 0, P.mkPitchClass 4, P.mkPitchClass 7]
            dState = H.CadenceState (H.Cadence "maj" H.Unison [P.mkPitchClass 0, P.mkPitchClass 4, P.mkPitchClass 7]) P.D H.FlatSpelling
        matchesLive context dState cmajCadence `shouldBe` False

      it "E major rejected when only D bass allowed" $ do
        let context = harmonicContext "*" "*" "D"  -- Only D bass notes
            -- E major from D: movement asc 2, intervals [0,4,7] → absolute [4,8,11]
            -- Bass note is 4 (E), not allowed
            emajCadence = H.Cadence "maj" (H.Asc (P.mkPitchClass 2)) [P.mkPitchClass 0, P.mkPitchClass 4, P.mkPitchClass 7]
            dState = H.CadenceState (H.Cadence "maj" H.Unison [P.mkPitchClass 0, P.mkPitchClass 4, P.mkPitchClass 7]) P.D H.FlatSpelling
        matchesLive context dState emajCadence `shouldBe` False

    describe "accepts chords with bass notes in allowed set" $ do
      it "D major accepted when only D bass allowed" $ do
        let context = harmonicContext "*" "*" "D"  -- Only D bass notes
            -- D major pedal: intervals [0,4,7] → absolute [2,6,9]
            -- Bass note is 2 (D), allowed
            dmajCadence = H.Cadence "maj" H.Unison [P.mkPitchClass 0, P.mkPitchClass 4, P.mkPitchClass 7]
            dState = H.CadenceState (H.Cadence "maj" H.Unison [P.mkPitchClass 0, P.mkPitchClass 4, P.mkPitchClass 7]) P.D H.FlatSpelling
        matchesLive context dState dmajCadence `shouldBe` True

      it "Chord with D in bass accepted (desc 5 movement to D root)" $ do
        let context = harmonicContext "*" "*" "D"  -- Only D bass notes
            -- From A (9), desc 5 → D (2), intervals [0,3,7] → absolute [2,5,9] → bass is 2 (D) ✓
            -- D minor chord with D in the bass (first element)
            chord = H.Cadence "min" (H.Desc (P.mkPitchClass 7)) [P.mkPitchClass 0, P.mkPitchClass 3, P.mkPitchClass 7]
            aState = H.CadenceState (H.Cadence "maj" H.Unison [P.mkPitchClass 0, P.mkPitchClass 4, P.mkPitchClass 7]) P.A H.FlatSpelling
        matchesLive context aState chord `shouldBe` True

    describe "wildcard roots accepts all bass notes" $ do
      it "C major accepted with wildcard roots" $ do
        let context = harmonicContext "*" "*" "*"  -- All bass notes allowed
            cmajCadence = H.Cadence "maj" (H.Desc (P.mkPitchClass 2)) [P.mkPitchClass 0, P.mkPitchClass 4, P.mkPitchClass 7]
            dState = H.CadenceState (H.Cadence "maj" H.Unison [P.mkPitchClass 0, P.mkPitchClass 4, P.mkPitchClass 7]) P.D H.FlatSpelling
        matchesLive context dState cmajCadence `shouldBe` True

      it "E major accepted with wildcard roots" $ do
        let context = harmonicContext "*" "*" "*"  -- All bass notes allowed
            emajCadence = H.Cadence "maj" (H.Asc (P.mkPitchClass 2)) [P.mkPitchClass 0, P.mkPitchClass 4, P.mkPitchClass 7]
            dState = H.CadenceState (H.Cadence "maj" H.Unison [P.mkPitchClass 0, P.mkPitchClass 4, P.mkPitchClass 7]) P.D H.FlatSpelling
        matchesLive context dState emajCadence `shouldBe` True

  describe "Chromatic Bass Target (rise/fall with out-of-key bass)" $ do
    it "allows chord with out-of-key bass when bass target exempts it" $ do
      -- D# (pc 3) is NOT in G major (1#) = {0,2,4,6,7,9,11}
      -- But with bassTarget = Just 3, the bass pitch is exempt from the overtone check.
      -- D# aug: root D# (3), intervals [0,4,8] → absolute [3,7,11]
      -- Upper pitches 7 (G) and 11 (B) ARE in G major → should pass
      let context = harmonicContext "*" "1#" "1# D#"  -- G major key, roots include D#
          pctx = parseContextOnce context
          eState = H.CadenceState (H.Cadence "min" H.Unison [P.mkPitchClass 0, P.mkPitchClass 3, P.mkPitchClass 7]) P.E H.SharpSpelling
          -- Movement from E (4) down 1 semitone to D# (3): Desc 1
          dsAugCadence = H.Cadence "aug" (H.Desc (P.mkPitchClass 1)) [P.mkPitchClass 0, P.mkPitchClass 4, P.mkPitchClass 8]
      matchesContextWithTarget (Just 3) pctx eState dsAugCadence `shouldBe` True

    it "rejects chord with out-of-key bass when no bass target set" $ do
      -- Same chord, same context, but without bass target exemption
      let context = harmonicContext "*" "1#" "1# D#"
          pctx = parseContextOnce context
          eState = H.CadenceState (H.Cadence "min" H.Unison [P.mkPitchClass 0, P.mkPitchClass 3, P.mkPitchClass 7]) P.E H.SharpSpelling
          dsAugCadence = H.Cadence "aug" (H.Desc (P.mkPitchClass 1)) [P.mkPitchClass 0, P.mkPitchClass 4, P.mkPitchClass 8]
      -- Without bass target, D# (3) fails the overtone check
      matchesContextWithTarget Nothing pctx eState dsAugCadence `shouldBe` False

    it "still rejects chord when upper voices are out of key" $ do
      -- D# major: root D# (3), intervals [0,4,7] → absolute [3,7,10]
      -- 10 (Bb) is NOT in G major → should fail even with bass exemption
      let context = harmonicContext "*" "1#" "1# D#"
          pctx = parseContextOnce context
          eState = H.CadenceState (H.Cadence "min" H.Unison [P.mkPitchClass 0, P.mkPitchClass 3, P.mkPitchClass 7]) P.E H.SharpSpelling
          dsMajCadence = H.Cadence "maj" (H.Desc (P.mkPitchClass 1)) [P.mkPitchClass 0, P.mkPitchClass 4, P.mkPitchClass 7]
      matchesContextWithTarget (Just 3) pctx eState dsMajCadence `shouldBe` False

  describe "Portmanteau Generation" $ do
    
    describe "makePortmanteau" $ do
      it "handles single composer" $ do
        makePortmanteau "bach"
          `shouldBe` Just "Bach"
      
      it "handles two composers equally (input order preserved)" $ do
        makePortmanteau "bach debussy"
          `shouldBe` Just "Baussy"
      
      it "handles two composers reversed (different result)" $ do
        makePortmanteau "debussy bach"
          `shouldBe` Just "Debuch"
      
      it "handles weighted blend (order matters, not weight)" $ do
        makePortmanteau "bach:3 debussy:1"
          `shouldBe` Just "Bacsy"
      
      it "handles weighted blend reversed" $ do
        makePortmanteau "bach:1 debussy:3"
          `shouldBe` Just "Bebussy"
      
      it "handles three composers (input order)" $ do
        makePortmanteau "bach stravinsky debussy"
          `shouldBe` Just "Baavinssy"
      
      it "handles wildcard" $ do
        makePortmanteau "*"
          `shouldBe` Nothing
      
      it "handles empty string" $ do
        makePortmanteau ""
          `shouldBe` Nothing
      
      it "capitalizes the result" $ do
        case makePortmanteau "bach" of
          Just result -> T.take 1 result `shouldBe` "B"
          Nothing -> expectationFailure "Expected Just result"
    
    describe "parseComposersWithOrder" $ do
      it "preserves input order with equal weights" $ do
        parseComposersWithOrder "bach debussy"
          `shouldBe` [("bach", 0.5), ("debussy", 0.5)]
      
      it "preserves input order with different weights" $ do
        parseComposersWithOrder "bach:1 debussy:3"
          `shouldBe` [("bach", 0.25), ("debussy", 0.75)]
      
      it "handles reversed order" $ do
        parseComposersWithOrder "debussy bach"
          `shouldBe` [("debussy", 0.5), ("bach", 0.5)]
      
      it "handles three composers with equal weights" $ do
        let result = parseComposersWithOrder "bach stravinsky debussy"
        map fst result `shouldBe` ["bach", "stravinsky", "debussy"]
        -- approximate equality for floating point
        all (\(_, w) -> abs (w - 1/3) < 1e-9) result `shouldBe` True
      
      it "handles wildcard" $ do
        parseComposersWithOrder "*"
          `shouldBe` []
      
      it "handles empty string" $ do
        parseComposersWithOrder ""
          `shouldBe` []
    
    describe "extractByPosition" $ do
      it "extracts from beginning for first position" $ do
        extractByPosition 0 3 "stravinsky" 0.5
          `shouldBe` "strav"
      
      it "extracts from middle for middle position" $ do
        extractByPosition 1 3 "bach" 0.25
          `shouldBe` "a"
      
      it "extracts from end for last position" $ do
        extractByPosition 2 3 "debussy" 0.25
          `shouldBe` "sy"
    
    describe "takeFromBeginning" $ do
      it "takes proportional characters from start" $ do
        takeFromBeginning "stravinsky" 0.5 `shouldBe` "strav"
      
      it "takes at least 1 character" $ do
        takeFromBeginning "bach" 0.1 `shouldBe` "b"
      
      it "rounds up using ceiling" $ do
        -- 4 * 0.3 = 1.2, ceiling = 2
        takeFromBeginning "bach" 0.3 `shouldBe` "ba"
    
    describe "takeFromEnd" $ do
      it "takes proportional characters from end" $ do
        takeFromEnd "debussy" 0.25 `shouldBe` "sy"
      
      it "takes at least 1 character" $ do
        takeFromEnd "bach" 0.1 `shouldBe` "h"
      
      it "rounds up using ceiling" $ do
        -- 7 * 0.3 = 2.1, ceiling = 3
        takeFromEnd "debussy" 0.3 `shouldBe` "ssy"
    
    describe "takeFromMiddle" $ do
      it "takes proportional characters from middle" $ do
        -- stravinsky has 10 chars, 50% = 5 chars
        -- start = (10 - 5) / 2 = 2
        -- take 5 from position 2 = "ravin"
        takeFromMiddle "stravinsky" 0.5 `shouldBe` "ravin"
      
      it "takes at least 1 character" $ do
        takeFromMiddle "bach" 0.1 `shouldBe` "a"
      
      it "favors earlier characters when ambiguous" $ do
        -- bach has 4 chars, 25% = 1 char
        -- start = (4 - 1) / 2 = 1 (integer division)
        -- take 1 from position 1 = "a"
        takeFromMiddle "bach" 0.25 `shouldBe` "a"

  describe "Dissonance Drift" $ do

    describe "dissonant/consonant modifiers" $ do
      it "dissonant sets drift to Dissonant" $ do
        _hcDrift (dissonant hContext) `shouldBe` Dissonant
      it "consonant sets drift to Consonant" $ do
        _hcDrift (consonant hContext) `shouldBe` Consonant
      it "hContext has Free drift" $ do
        _hcDrift hContext `shouldBe` Free
      it "harmonicContext defaults to Free" $ do
        _hcDrift (harmonicContext "*" "*" "*") `shouldBe` Free

    describe "applyDriftFilter" $ do
      -- Test data: CadenceState with a major triad (dissonance = 6)
      let majIntervals = [P.mkPitchClass 0, P.mkPitchClass 4, P.mkPitchClass 7]
          majCadence = H.Cadence "maj" H.Unison majIntervals
          majState = H.CadenceState majCadence P.C H.FlatSpelling

          -- Candidates with varying dissonance
          -- Major triad [0,4,7]: dissonance = 6
          candMaj = (H.Cadence "maj" (H.Asc (P.mkPitchClass 5)) majIntervals, 100.0)
          -- Diminished [0,3,6]: dissonance = 32 (has tritone)
          dimIntervals = [P.mkPitchClass 0, P.mkPitchClass 3, P.mkPitchClass 6]
          candDim = (H.Cadence "dim" (H.Asc (P.mkPitchClass 3)) dimIntervals, 80.0)
          -- Sus2 [0,2,7]: dissonance = 9
          sus2Intervals = [P.mkPitchClass 0, P.mkPitchClass 2, P.mkPitchClass 7]
          candSus2 = (H.Cadence "sus2" (H.Asc (P.mkPitchClass 2)) sus2Intervals, 90.0)

          pool = [candMaj, candDim, candSus2]

      it "Free returns pool unchanged" $ do
        applyDriftFilter Free majState pool `shouldBe` pool

      it "Dissonant keeps candidates with dissonance >= current (6)" $ do
        -- maj=6 (>=6 yes), dim=32 (>=6 yes), sus2=9 (>=6 yes)
        let result = applyDriftFilter Dissonant majState pool
        length result `shouldBe` 3

      it "Consonant keeps candidates with dissonance <= current (6)" $ do
        -- maj=6 (<=6 yes), dim=32 (<=6 no), sus2=9 (<=6 no)
        let result = applyDriftFilter Consonant majState pool
        length result `shouldBe` 1
        fst (head result) `shouldBe` fst candMaj

      it "Dissonant from high-dissonance state filters out consonant chords" $ do
        -- Start from diminished (dissonance = 32)
        let dimState = H.CadenceState (H.Cadence "dim" H.Unison dimIntervals) P.C H.FlatSpelling
            result = applyDriftFilter Dissonant dimState pool
        -- Only dim (32) passes >= 32
        length result `shouldBe` 1
        fst (head result) `shouldBe` fst candDim

      it "Consonant from low-dissonance state filters out dissonant chords" $ do
        -- Start from sus2 (dissonance = 9)
        let sus2State = H.CadenceState (H.Cadence "sus2" H.Unison sus2Intervals) P.C H.FlatSpelling
            result = applyDriftFilter Consonant sus2State pool
        -- maj=6 (<=9 yes), sus2=9 (<=9 yes), dim=32 (<=9 no)
        length result `shouldBe` 2

      it "falls back to full pool when filter empties it" $ do
        -- Create a state with cluster dissonance higher than anything in pool
        let clusterIntervals = [P.mkPitchClass 0, P.mkPitchClass 1, P.mkPitchClass 2]
            clusterCadence = H.Cadence "cluster" H.Unison clusterIntervals
            clusterState = H.CadenceState clusterCadence P.C H.FlatSpelling
        -- cluster dissonance = 40, nothing in pool >= 40
        dissonanceScore [0,1,2] `shouldBe` 40
        let result = applyDriftFilter Dissonant clusterState pool
        -- Should fall back to full pool
        result `shouldBe` pool

      it "preserves pool ordering (scoring priority)" $ do
        let result = applyDriftFilter Dissonant majState pool
        -- All pass (>= 6), order should be preserved
        map snd result `shouldBe` [100.0, 80.0, 90.0]

  describe "Context Modifiers" $ do

    describe "hcOvertones" $ do
      it "sets overtone filter" $ do
        let ctx = hcOvertones "E A D G" $ hContext
        _hcOvertones ctx `shouldBe` "E A D G"

      it "hContext alone has wildcard overtones" $ do
        _hcOvertones hContext `shouldBe` "*"

    describe "hcKey" $ do
      it "sets key filter" $ do
        let ctx = hcKey "1#" $ hContext
        _hcKey ctx `shouldBe` "1#"

      it "hContext alone has wildcard key" $ do
        _hcKey hContext `shouldBe` "*"

    describe "hcRoots" $ do
      it "sets roots filter" $ do
        let ctx = hcRoots "C E G" $ hContext
        _hcRoots ctx `shouldBe` "C E G"

      it "hContext alone has wildcard roots" $ do
        _hcRoots hContext `shouldBe` "*"

    describe "modifier composition" $ do
      it "all modifiers compose in any order" $ do
        let ctx = invSkip 2 $ consonant $ hcRoots "C G" $ hcKey "1#" $ hcOvertones "E A D G" $ hContext
        _hcOvertones ctx `shouldBe` "E A D G"
        _hcKey ctx `shouldBe` "1#"
        _hcRoots ctx `shouldBe` "C G"
        _hcDrift ctx `shouldBe` Consonant
        _hcInversionSpacing ctx `shouldBe` 2

      it "later modifiers override earlier ones" $ do
        let ctx = hcKey "2#" $ hcKey "1#" $ hContext
        _hcKey ctx `shouldBe` "2#"

    describe "invSkip modifier" $ do
      it "sets inversion spacing on context" $ do
        let ctx = invSkip 3 $ hContext
        _hcInversionSpacing ctx `shouldBe` 3

      it "default context has inversion spacing 0" $ do
        _hcInversionSpacing hContext `shouldBe` 0

      it "composes with other modifiers" $ do
        let ctx = invSkip 2 $ dissonant $ hContext
        _hcInversionSpacing ctx `shouldBe` 2
        _hcDrift ctx `shouldBe` Dissonant

  describe "Modifier-Based Gen API" $ do

    describe "defaultGenConfig" $ do
      it "has default len 4" $ do
        _gcLen defaultGenConfig `shouldBe` 4

      it "has default seek '*'" $ do
        _gcSeek defaultGenConfig `shouldBe` "*"

      it "has default entropy 0.2" $ do
        _gcEntropy defaultGenConfig `shouldBe` 0.2

      it "has default verbosity Silent" $ do
        _gcVerbosity defaultGenConfig `shouldBe` Silent

      it "has default tonal hContext" $ do
        _gcTonal defaultGenConfig `shouldBe` hContext

    describe "gen / gen' / gen''" $ do
      it "gen has Silent verbosity" $ do
        _gcVerbosity gen `shouldBe` Silent

      it "gen' has Standard verbosity" $ do
        _gcVerbosity gen' `shouldBe` Standard

      it "gen'' has Verbose verbosity" $ do
        _gcVerbosity gen'' `shouldBe` Verbose

    describe "modifiers" $ do
      it "len sets _gcLen" $ do
        _gcLen (len 8 $ gen) `shouldBe` 8

      it "entropy sets _gcEntropy" $ do
        _gcEntropy (entropy 0.5 $ gen) `shouldBe` 0.5

      it "tonal sets _gcTonal" $ do
        let ctx = hcKey "0#" $ hContext
        _gcTonal (tonal ctx $ gen) `shouldBe` ctx

      it "cue sets _gcCue to pure state" $ do
        let start = H.initCadenceState 0 "C" [0,4,7]
        result <- _gcCue (cue start $ gen)
        H.stateCadenceRoot result `shouldBe` P.C

      it "modifiers compose left to right" $ do
        let gc = entropy 0.5 $ len 8 $ gen
        _gcLen gc `shouldBe` 8
        _gcEntropy gc `shouldBe` 0.5
        _gcVerbosity gc `shouldBe` Silent

      it "later modifiers override earlier ones" $ do
        let gc = len 4 $ len 8 $ gen
        _gcLen gc `shouldBe` 4

      it "full modifier chain preserves all settings" $ do
        let start = H.initCadenceState 0 "C" [0,4,7]
            ctx = hcKey "0#" $ hContext
            gc = entropy 0.3 $ tonal ctx $ len 4 $ cue start $ gen'
        _gcLen gc `shouldBe` 4
        _gcEntropy gc `shouldBe` 0.3
        _gcTonal gc `shouldBe` ctx
        _gcVerbosity gc `shouldBe` Standard

  describe "genGrid" $ do
    it "has GridMode" $ do
      case _gcMode genGrid of
        GridMode -> pure ()
        _ -> expectationFailure "expected GridMode"

    it "len modifier works" $ do
      _gcLen (len 8 $ genGrid) `shouldBe` 8

    it "cue modifier works" $ do
      let start = H.initCadenceState 0 "C" [0,4,7]
      result <- _gcCue (cue start $ genGrid)
      H.stateCadenceRoot result `shouldBe` P.C

  describe "genFrom" $ do
    it "sets FromProg mode with correct range" $ do
      let cs = H.initCadenceState 0 "C" [0,4,7]
          prog = PC.fromProgression $ Prog.fromCadenceStates [cs, cs, cs, cs]
          gc = genFrom prog 2 3
      case _gcMode gc of
        FromProg _ s e -> do { s `shouldBe` 2; e `shouldBe` 3 }
        _ -> expectationFailure "expected FromProg"

    it "sets len to range size (non-wrapping)" $ do
      let cs = H.initCadenceState 0 "C" [0,4,7]
          prog = PC.fromProgression $ Prog.fromCadenceStates [cs, cs, cs, cs]
      _gcLen (genFrom prog 2 3) `shouldBe` 2

    it "sets len to range size (wrapping)" $ do
      let cs = H.initCadenceState 0 "C" [0,4,7]
          prog = PC.fromProgression $ Prog.fromCadenceStates [cs, cs, cs, cs]
      _gcLen (genFrom prog 4 2) `shouldBe` 3

    it "len modifier overrides range size" $ do
      let cs = H.initCadenceState 0 "C" [0,4,7]
          prog = PC.fromProgression $ Prog.fromCadenceStates [cs, cs, cs, cs]
      _gcLen (len 8 $ genFrom prog 2 3) `shouldBe` 8

    it "infers cue from position before start" $ do
      let csC = H.initCadenceState 0 "C" [0,4,7]
          csE = H.initCadenceState 0 "E" [0,4,7]
          prog = PC.fromProgression $ Prog.fromCadenceStates [csC, csE, csC, csC]
          gc = genFrom prog 3 4  -- cue should be position 2 (E)
      result <- _gcCue gc
      H.stateCadenceRoot result `shouldBe` P.E

    it "infers cue wrapping to last position when start=1" $ do
      let csC = H.initCadenceState 0 "C" [0,4,7]
          csG = H.initCadenceState 0 "G" [0,4,7]
          prog = PC.fromProgression $ Prog.fromCadenceStates [csC, csC, csC, csG]
          gc = genFrom prog 1 2  -- cue should be position 4 (G)
      result <- _gcCue gc
      H.stateCadenceRoot result `shouldBe` P.G

  -- These tests run without Neo4j — offline mode uses only the consonanceFallback mechanism
  describe "offline mode (seek \"none\")" $ do
    it "generates a progression without Neo4j connection" $ do
      let start = H.initCadenceState 0 "C" [0,4,7]
      prog <- genSilent start 4 "none" 0.5 hContext
      Prog.progLength prog `shouldBe` 4

    it "returns correct length for various sizes" $ do
      let start = H.initCadenceState 0 "G" [0,4,7]
      prog8 <- genSilent start 8 "none" 0.2 hContext
      Prog.progLength prog8 `shouldBe` 8

    it "respects key context filter offline: every chord lies in the key" $ do
      let ctx = hcKey "0#" hContext  -- C major
          start = H.initCadenceState 0 "C" [0,4,7]
          cMajor = [0, 2, 4, 5, 7, 9, 11]
          tones cs = [ (P.unPitchClass i + P.unPitchClass (P.pitchClass (H.stateCadenceRoot cs))) `mod` 12
                     | i <- H.cadenceIntervals (H.stateCadence cs) ]
      prog <- genSilent start 8 "none" 0.6 ctx
      Prog.progLength prog `shouldBe` 8
      all (all (`elem` cMajor) . tones) (toList (Prog.unProgression prog)) `shouldBe` True

    it "seek \"none\" modifier works end-to-end" $ do
      let start = H.initCadenceState 0 "C" [0,4,7]
      prog <- seek "none" $ cue start $ len 4 $ gen
      PC.pcLength prog `shouldBe` 4

  describe "genFrom family uniformity (regen never mixes families)" $ do
    let barSizes pc =
          [ length (H.cadenceIntervals (H.stateCadence cs))
          | cs <- toList (Prog.unProgression (PC.triadLayer pc)) ]

    it "genFrom on a hand-built 4-note source keeps untouched bars, regens as triads" $ do
      let src = PC.fromProgression $ Prog.fromCadenceStates
            [ H.mkCadenceStatePCs r H.Unison ivs
            | (r, ivs) <- [ (P.C,  [0,4,7,10]), (P.F,  [0,3,7,10])
                          , (P.Bb, [0,4,7,11]), (P.Eb, [0,3,7,10])
                          , (P.Ab, [0,4,7,10]) ] ]
      PC.pcFamily src `shouldBe` PC.FExtended
      out <- seek "none" $ genFrom src 2 3
      -- Extended sources regenerate triadic (with a printed notice); the
      -- kept 4-note bars are untouched.
      barSizes out `shouldBe` [4, 3, 3, 4, 4]

    it "genFrom on a triad source regenerates 3-note bars" $ do
      let start = H.initCadenceState 0 "C" [0,4,7]
      src <- seek "none" $ cue start $ len 5 $ gen
      out <- seek "none" $ genFrom src 2 3
      barSizes out `shouldBe` replicate 5 3

  describe "corpusFunctionality (graph keyspace naming)" $ do
    it "names inversion forms as the corpus stores them" $ do
      H.corpusFunctionality [P.P 0, P.P 3, P.P 8] `shouldBe` "maj_1stInv"
      H.corpusFunctionality [P.P 0, P.P 5, P.P 8] `shouldBe` "min_2ndInv"
      H.corpusFunctionality [P.P 0, P.P 2, P.P 7] `shouldBe` "sus4_1stInv"
      H.corpusFunctionality [P.P 0, P.P 5, P.P 10] `shouldBe` "sus4_2ndInv"
      H.corpusFunctionality [P.P 0, P.P 4, P.P 7] `shouldBe` "maj"

    it "constructCadence keys are corpus-shaped for inversions" $ do
      show (H.constructCadence ("desc 1", "[P 0,P 3,P 8]"))
        `shouldBe` "( desc 1 -> maj_1stInv )"
  describe "key-signature spelling bias (walk)" $ do
    it "a five-flat walk spells flat throughout" $ do
      let start = H.initCadenceState 0 "Db" [0,4,7]
      pc <- seek "none" $ cue start $ tonal (hcKey "5b" hContext) $ len 8 $ entropy 0.6 $ gen
      let sps = [ H.stateSpelling cs
                | cs <- toList (Prog.unProgression (PC.triadLayer pc)) ]
      sps `shouldBe` replicate 8 H.FlatSpelling

    it "a three-sharp walk spells sharp throughout" $ do
      let start = H.initCadenceState 0 "A" [0,4,7]
      pc <- seek "none" $ cue start $ tonal (hcKey "3#" hContext) $ len 8 $ entropy 0.6 $ gen
      let sps = [ H.stateSpelling cs
                | cs <- toList (Prog.unProgression (PC.triadLayer pc)) ]
      sps `shouldBe` replicate 8 H.SharpSpelling

  describe "keySpellingOf (per-token enharmonic vote)" $ do
    it "single and multi flat-side keys vote flat" $ do
      keySpellingOf "5b" `shouldBe` Just H.FlatSpelling
      keySpellingOf "2b 5b" `shouldBe` Just H.FlatSpelling
      keySpellingOf "f bb" `shouldBe` Just H.FlatSpelling
    it "sharp-side note-name keys vote sharp" $ do
      keySpellingOf "g d" `shouldBe` Just H.SharpSpelling
      keySpellingOf "b" `shouldBe` Just H.SharpSpelling
      keySpellingOf "3#" `shouldBe` Just H.SharpSpelling
    it "mixed, neutral, and wildcard keys abstain" $ do
      keySpellingOf "2b 3#" `shouldBe` Nothing
      keySpellingOf "0#" `shouldBe` Nothing
      keySpellingOf "c" `shouldBe` Nothing
      keySpellingOf "*" `shouldBe` Nothing
    it "removal tokens do not vote" $ do
      keySpellingOf "1b -G" `shouldBe` Just H.FlatSpelling


  describe "tonal auto-cue (uncued generation respects the R constraints)" $ do
    let ebSet = [0,2,3,5,7,8,10] :: [Int]
        barPCs cs =
          let r = P.unPitchClass (P.pitchClass (H.stateCadenceRoot cs))
          in [ (r + P.unPitchClass i) `mod` 12 | i <- H.cadenceIntervals (H.stateCadence cs) ]

    it "hcKey constrains every uncued draw to the key set" $ do
      let gc = (tonal (hcKey "3b" hContext) gen)
      draws <- mapM (const (tonalStartCue gc)) [1 .. 20 :: Int]
      all (all (`elem` ebSet) . barPCs) draws `shouldBe` True

    it "hcRoots pins the cue root" $ do
      let gc = (tonal (hcRoots "Eb" (hcKey "3b" hContext)) gen)
      draws <- mapM (const (tonalStartCue gc)) [1 .. 10 :: Int]
      let rootOf cs = P.unPitchClass (P.pitchClass (H.stateCadenceRoot cs))
      map rootOf draws `shouldBe` replicate 10 3

    it "a fully wildcard context defers to the legacy draw (major triad)" $ do
      draws <- mapM (const (tonalStartCue gen)) [1 .. 10 :: Int]
      let ivs cs = map P.unPitchClass (H.cadenceIntervals (H.stateCadence cs))
      all ((== [0,4,7]) . ivs) draws `shouldBe` True

    it "uncued offline gen opens in key end-to-end" $ do
      s <- seek "none" $ len 1 $ tonal (hcKey "3b" hContext) $ gen
      case Prog.getCadenceState (PC.triadLayer s) 1 of
        Nothing -> expectationFailure "empty progression"
        Just cs -> all (`elem` ebSet) (barPCs cs) `shouldBe` True

    it "rootPositionCue rejects inversion shapes and passes root-position ones" $ do
      let st ivs = H.initCadenceState 0 "C" ivs
      -- maj/min 1st and 2nd inversion shapes (would display as slash chords)
      map (rootPositionCue . st) [[0,3,8],[0,4,9],[0,5,9],[0,5,8]] `shouldBe` [False,False,False,False]
      -- root position, including the sus2/4 names that carry a '/' character
      map (rootPositionCue . st) [[0,4,7],[0,3,7],[0,2,7],[0,2,5],[0,5,7]] `shouldBe` [True,True,True,True,True]

    it "no random cue is ever a slash chord (tonal pool, 40 draws)" $ do
      let gc = (tonal (hcKey "3b" hContext) gen)
      draws <- mapM (const (tonalStartCue gc)) [1 .. 40 :: Int]
      all rootPositionCue draws `shouldBe` True

    it "an explicit cue always wins over the context" $ do
      let start = H.initCadenceState 0 "E" [0,4,7]
      s <- seek "none" $ len 1 $ cue start $ tonal (hcKey "3b" hContext) $ gen
      case Prog.getCadenceState (PC.triadLayer s) 1 of
        Nothing -> expectationFailure "empty progression"
        Just cs -> sort (barPCs cs) `shouldBe` [4,8,11]

  describe "context warnings (what the filter strings could not mean)" $ do
    let warnings = pcWarnings . parseContextOnce
        about w  = filter (w `isInfixOf`)

    it "a context that reads cleanly and admits chords says nothing" $ do
      warnings hContext `shouldBe` []
      warnings (hcRoots "0# fall1" (hcKey "0#" hContext)) `shouldBe` []
      warnings (hcPedal "E B?" (hcOvertones "E A D G" hContext)) `shouldBe` []

    it "a pedal token that is not a note name is named" $
      length (about "pedal: unrecognised" (warnings (hcPedal "C' H G?" hContext))) `shouldBe` 2

    it "a required pedal tone outside the allowed tones is named; a preferred one is not" $ do
      about "no chord can hold it" (warnings (hcPedal "Db" (hcKey "0#" hContext)))
        `shouldSatisfy` (\ws -> length ws == 1 && all ("Db" `isInfixOf`) ws)
      about "no chord can hold it" (warnings (hcPedal "Db?" (hcKey "0#" hContext))) `shouldBe` []

    it "under a rise or fall an allowed root outside the tones can still hold the pedal" $ do
      -- the fall target is exempt from the tone set, so a chord can sit on C
      about "no chord can hold it"
        (warnings (hcPedal "C" (hcRoots "0# fall1" (hcOvertones "E A D G" hContext)))) `shouldBe` []
      length (about "no chord can hold it"
        (warnings (hcPedal "Bb" (hcRoots "0# fall1" (hcOvertones "E A D G" hContext))))) `shouldBe` 1

    it "more required pedal tones than a triad holds is named" $ do
      length (about "a triad holds three" (warnings (hcPedal "D F A B" (hcKey "0#" hContext)))) `shouldBe` 1
      about "a triad holds three" (warnings (hcPedal "D F A B?" (hcKey "0#" hContext))) `shouldBe` []

    it "a blank filter is not a wildcard, and says so" $ do
      length (about "blank filter" (warnings (hcKey "" hContext))) `shouldBe` 1
      length (about "blank filter" (warnings (hcOvertones "" hContext))) `shouldBe` 1
      length (about "names no roots" (warnings (hcRoots "rise1" hContext))) `shouldBe` 1

    it "filters that leave no chord to build are named once" $ do
      length (about "no chord fits" (warnings (hcKey "C" hContext))) `shouldBe` 1
      length (about "no chord fits" (warnings (hcRoots "F#" (hcKey "0#" hContext)))) `shouldBe` 1
      -- a rise or fall may carry the bass outside the tones, so the roots need not meet them
      about "no chord fits" (warnings (hcRoots "F# rise1" (hcKey "0#" hContext))) `shouldBe` []

    it "a tristrata token that is not an index is named" $
      length (about "tristrata: unrecognised" (warnings (hcTristrata "5 fifteen" hContext))) `shouldBe` 1

    it "a token no filter reads is named with the filter and the string it stands in" $ do
      warnings (hcOvertones "E A H" hContext)
        `shouldBe` ["⚠ overtones: unrecognised token 'H' in \"E A H\" (ignored)"]
      warnings (hcKey "0# Q" hContext)
        `shouldBe` ["⚠ key: unrecognised token 'Q' in \"0# Q\" (ignored)"]
      warnings (hcRoots "C Zz" hContext)
        `shouldBe` ["⚠ roots: unrecognised token 'Zz' in \"C Zz\" (ignored)"]

    it "the roots words key and tones are read as the sets they stand for, not named" $ do
      warnings (hcRoots "key" (hcKey "1#" hContext)) `shouldBe` []
      warnings (hcRoots "tones" (hcKey "1#" (hcOvertones "E A D G" hContext))) `shouldBe` []

  describe "applyPedalFilter (a pedal thins the pool, never empties it)" $ do
    let cur = H.initCadenceState 0 "C" [0,4,7]
        cad mv ivs = H.Cadence "" mv (map P.mkPitchClass ivs)
        pool = [ (cad H.Unison [0,4,7], 'a')                        -- C E G
               , (cad (H.Desc (P.mkPitchClass 5)) [0,4,7], 'b')     -- G B D
               , (cad (H.Asc (P.mkPitchClass 2)) [0,3,7], 'c') ]    -- D F A
        held p = map snd (applyPedalFilter (parseContextOnce (hcPedal p hContext)) cur pool)

    it "a required tone keeps only the chords that hold it" $
      held "G" `shouldBe` "ab"

    it "a required tone no candidate holds is given up for the step" $
      held "Db" `shouldBe` "abc"

    it "a preferred tone no candidate holds is given up too" $
      held "Db?" `shouldBe` "abc"

    it "required tones still bind when the preferred ones cannot be met" $
      held "G Db?" `shouldBe` "ab"

    -- preferred tones bind only while enough candidates hold them
    let withG n = [ (cad H.Unison [0,4,7], i) | i <- [1 .. n :: Int] ]
        other   = (cad (H.Asc (P.mkPitchClass 2)) [0,3,7], 0)
        preferG p = map snd (applyPedalFilter (parseContextOnce (hcPedal "G?" hContext)) cur p)

    it "a preferred tone binds while ten candidates hold it" $
      preferG (other : withG 10) `shouldBe` [1 .. 10]

    it "a preferred tone is given up when fewer than ten hold it" $
      preferG (other : withG 9) `shouldBe` (0 : [1 .. 9])

  describe "renderCandidate (the trace's Candidates line)" $ do
    it "names each candidate on the root its own movement reaches, in the spelling given" $ do
      renderCandidate P.flat 0 "( asc 5 -> maj )" `shouldBe` Just "F maj"
      renderCandidate P.flat 0 "( pedal -> maj_1stInv )" `shouldBe` Just "C maj_1stInv"
      renderCandidate P.flat 0 "( desc 2 -> min )" `shouldBe` Just "Bb min"
      renderCandidate P.sharp 0 "( desc 2 -> min )" `shouldBe` Just "A# min"

    it "leaves text that is not a graph key alone" $ do
      renderCandidate P.flat 0 "maj" `shouldBe` Nothing
      renderCandidate P.flat 0 "( sideways -> maj )" `shouldBe` Nothing

  describe "fallback candidates (triadToCadenceFrom)" $ do
    let onBass b f = H.CadenceState (H.Cadence "x" H.Unison (map P.mkPitchClass f))
                                    (P.flat (P.mkPitchClass b)) H.FlatSpelling
        -- a root-position bar, both inversions of a major triad, a diminished inversion
        currents = [ onBass 0 [0,4,7], onBass 4 [0,3,8], onBass 7 [0,5,9], onBass 2 [0,3,9] ]
        triads   = [ [b, b + x, b + y] | b <- [0 .. 11], x <- [1 .. 11], y <- [x + 1 .. 11] ]

    it "a candidate lands on the very triad it was built from, whatever either chord's inversion" $
      mapM_ (\frame ->
        [ arrivalPitches frame cur (triadToCadenceFrom frame cur t) == map (`mod` 12) t
        | cur <- currents, t <- triads ] `shouldSatisfy` and)
        [H.RootMotion, H.BassMotion]

    it "its movement is root motion in the root frame: C over E to F major is up a fourth" $ do
      H.cadenceMovement (triadToCadenceFrom H.RootMotion (onBass 4 [0,3,8]) [5, 9, 0])
        `shouldBe` H.Asc (P.mkPitchClass 5)
      H.cadenceMovement (triadToCadenceFrom H.BassMotion (onBass 4 [0,3,8]) [5, 9, 0])
        `shouldBe` H.Asc (P.mkPitchClass 1)

    it "it is named as the corpus names its form" $
      show (triadToCadenceFrom H.RootMotion (onBass 0 [0,4,7]) [4, 7, 0]) `shouldBe` "( pedal -> maj_1stInv )"

  describe "generated bars store root motion (offline walks)" $ do
    let layerBars sel s = toList (Prog.unProgression (sel s))
        -- each bar's movement is the one that carries the bar before to it
        rootFramed sts = and [ H.movementBetween H.RootMotion a b == H.cadenceMovement (H.stateCadence b)
                             | (a, b) <- zip sts (drop 1 sts) ]
        inverted = any (H.isInversion . H.stateCadence)
        walks g = mapM (const (seek "none" $ entropy 0.6 $ len 24 $ g)) [1 :: Int, 2, 3]

    it "gen: every bar, inverted or not, is reached by the movement it stores" $ do
      ss <- walks gen
      map (layerBars PC.triadLayer) ss `shouldSatisfy` all rootFramed
      -- the walks do take inversions, so the frame is exercised
      concatMap (layerBars PC.triadLayer) ss `shouldSatisfy` inverted

    it "gen: a fallback bar is named as the corpus names its form, so its show is a graph key" $ do
      ss <- walks gen
      [ show (H.stateCadence b) == show (H.walkTriadCadence (H.stateCadence b))
        | s <- ss, b <- drop 1 (layerBars PC.triadLayer s) ] `shouldSatisfy` and

    it "genE: the foundation and both partner chains keep the root frame" $ do
      ss <- walks genE
      [ layerBars sel s | s <- ss, sel <- [PC.triadLayer, PC.strataLayer, PC.modeLayer] ]
        `shouldSatisfy` all rootFramed

    it "genFrom: the bars either side of a regenerated range keep the root frame" $ do
      s  <- seek "none" $ entropy 0.6 $ len 12 $ gen
      s' <- seek "none" $ entropy 0.6 $ genFrom s 4 7
      layerBars PC.triadLayer s' `shouldSatisfy` rootFramed
      e  <- seek "none" $ entropy 0.6 $ len 12 $ genE
      e' <- seek "none" $ entropy 0.6 $ genFrom e 4 7
      [ layerBars sel e' | sel <- [PC.triadLayer, PC.strataLayer, PC.modeLayer] ]
        `shouldSatisfy` all rootFramed

  describe "a rise or fall whose exact root is out of reach (offline walk)" $ do
    let basses s = map (P.pitchClass . H.stateCadenceRoot) (toList (Prog.unProgression (PC.triadLayer s)))
        steps s  = zipWith H.toMovement (basses s) (drop 1 (basses s))
        rising m  = case m of { H.Asc _ -> True; _ -> False }
        falling m = case m of { H.Desc _ -> True; _ -> False }

    it "rise1 keeps rising past a chromatic root no chord can be built on" $ do
      -- from D the next root is D#, outside the key's tones
      let start = H.initCadenceState 0 "G" [0,4,7]
      s <- seek "none" $ cue start $ len 8 $ entropy 0.3
             $ tonal (hcRoots "1# D# rise1" (hcKey "1#" hContext)) $ gen
      steps s `shouldSatisfy` all rising

    it "fall1 keeps falling past a root outside the overtone set" $ do
      -- from D the next root down is C, which no string or partial gives
      let start = H.initCadenceState 0 "E" [0,3,7]
      s <- seek "none" $ cue start $ len 8 $ entropy 0.3
             $ tonal (hcRoots "0# fall1" (hcOvertones "E A D G" hContext)) $ gen
      steps s `shouldSatisfy` all falling

  describe "a chord the context holds in place" $ do
    it "is stored as held on every bar after the first, whatever motion brought the cue" $ do
      -- the key names one pitch, so no chord fits and the walk holds its cue
      let arrived = H.toMovement (P.mkPitchClass 7) (P.mkPitchClass 0)
          cueUp   = H.CadenceState (H.Cadence "maj" arrived (map P.mkPitchClass [0,4,7])) P.C H.FlatSpelling
      arrived `shouldNotBe` H.Unison
      pc <- seek "none" $ cue cueUp $ tonal (hcKey "C" hContext) $ len 4 $ gen
      map (H.cadenceMovement . H.stateCadence) (toList (Prog.unProgression (PC.triadLayer pc)))
        `shouldBe` [arrived, H.Unison, H.Unison, H.Unison]

  describe "memoised (a source that asks once)" $ do
    it "asks the source it wraps once for each key, and answers the same after" $ do
      asked <- newIORef ([] :: [T.Text])
      let cad    = H.Cadence "maj" H.Unison (map P.mkPitchClass [0,4,7])
          source key = modifyIORef' asked (key :) >> pure [(cad, fromIntegral (T.length key))]
      remembered <- memoised source
      answers <- mapM remembered ["a", "bb", "a", "a", "bb", "ccc"]
      map (map snd) answers `shouldBe` [[1], [2], [1], [1], [2], [3]]
      reverse <$> readIORef asked `shouldReturn` ["a", "bb", "ccc"]

    it "a generation handed a source draws on it and opens none of its own" $ do
      asked <- newIORef (0 :: Int)
      let source _ = modifyIORef' asked (+ 1) >> pure []
          cueC = H.initCadenceState 0 "C" [0,4,7]
      -- the seek names a graph; with a source in hand it is never opened
      _ <- execGenConfig ((cue cueC (len 5 gen)) { _gcSeek = "*", _gcSource = Just source })
      readIORef asked `shouldReturn` 4

  describe "crossOff (the seek spell-check)" $ do
    it "a blend name is seen on an edge whatever case the edge key is written in" $ do
      let unseen = Set.fromList ["bach", "debussy"]
          rows   = [((), Map.fromList [("Bach", 2.0)]), ((), Map.fromList [("mozart", 1.0)])]
      crossOff unseen rows `shouldBe` Set.fromList ["debussy"]

  describe "genFrom's inferred cue" $ do
    let bar nn mv = H.CadenceState (H.Cadence "maj" mv (map P.mkPitchClass [0,4,7])) nn H.FlatSpelling
        -- C F G Bb as a walk from C stores them: bar 1 keeps its cue's pedal
        src = PC.fromProgression (Prog.fromCadenceStates
                [bar P.C H.Unison, bar P.F (H.Asc (P.P 5)), bar P.G (H.Asc (P.P 2)), bar P.Bb (H.Asc (P.P 3))])
        cueOf gc = (\cs -> (H.stateCadenceRoot cs, H.cadenceMovement (H.stateCadence cs))) <$> _gcCue gc

    it "is the bar before the range, as the walk left it" $
      cueOf (genFrom src 3 4) `shouldReturn` (P.F, H.Asc (P.P 5))

    it "is keyed by the motion that closes the loop when it is bar 1" $
      -- Bb to C: a tone up, not the pedal the first cue began with
      cueOf (genFrom src 2 3) `shouldReturn` (P.C, H.Asc (P.P 2))

    it "is keyed by the order the bars now stand in, whatever a combinator left stored" $ do
      let turned = PC.fromProgression (Prog.fromCadenceStates
                     [bar P.G (H.Asc (P.P 2)), bar P.Bb (H.Asc (P.P 3)), bar P.C H.Unison, bar P.F (H.Asc (P.P 5))])
      -- G now follows F: a tone up; C follows Bb
      cueOf (genFrom turned 2 2) `shouldReturn` (P.G, H.Asc (P.P 2))
      cueOf (genFrom turned 4 4) `shouldReturn` (P.C, H.Asc (P.P 2))

  describe "cueEscape (the notice for a bar 1 outside R)" $ do
    -- C major with Bb allowed as a root: Bb major is Bb D F, its root the
    -- one tone outside the key.
    let ctx = hcRoots "Bb" (hcKey "0#" hContext)
        bbMaj = H.initCadenceState 0 "Bb" [0,4,7]

    it "names a given cue's tone outside the key" $
      cueEscape False ctx bbMaj `shouldSatisfy` maybe False ("contains Bb outside the key/overtone set" `isInfixOf`)

    it "lets a drawn cue's root stand outside the key, as the draw takes it from the roots filter" $
      cueEscape True ctx bbMaj `shouldBe` Nothing

    it "still names a drawn cue's other tones and a root outside the allowed roots" $ do
      let cMin = H.initCadenceState 0 "C" [0,3,7]   -- Eb is outside C major; C is not an allowed root
      cueEscape True ctx cMin `shouldSatisfy`
        maybe False (\m -> "contains Eb" `isInfixOf` m && "root C outside the allowed roots" `isInfixOf` m)

  describe "freezeCue (one cue for every attempt)" $ do
    let bar nn = H.CadenceState (H.Cadence "m7" H.Unison (map P.mkPitchClass [0,3,7,10])) nn H.FlatSpelling
        jazzSrc = (PC.fromProgression (Prog.fromCadenceStates [bar P.D, bar P.G, bar P.C, bar P.F]))
                    { PC.pcFamily = PC.FJazz }
        override = H.initCadenceState 0 "Eb" [0,4,7]

    it "marks a drawn cue as given, so no attempt draws again" $ do
      gc <- freezeCue gen
      _gcCueExplicit gc `shouldBe` True

    it "leaves a regeneration saying whether its cue is the bar before or the caller's" $ do
      inferred <- freezeCue (genFrom jazzSrc 2 3)
      _gcCueExplicit inferred `shouldBe` False
      (H.stateCadenceRoot <$> _gcCue inferred) `shouldReturn` P.D
      given <- freezeCue (cue override (genFrom jazzSrc 2 3))
      _gcCueExplicit given `shouldBe` True
      (H.stateCadenceRoot <$> _gcCue given) `shouldReturn` P.Eb

  describe "directionViolations (attempt ranking compliance measure)" $ do
    -- 3b is Eb major: Eb F G Ab Bb C D. The spec steers the bass, so the
    -- bars are told apart by the bass they sit on.
    let on nn = H.CadenceState (H.Cadence "maj" H.Unison (map P.mkPitchClass [0,4,7])) nn H.FlatSpelling
        mkProg = Prog.fromCadenceStates . map on
        pctxFor roots = parseContextOnce (hcRoots roots (hcKey "3b" hContext))
        inC roots = parseContextOnce (hcRoots roots (hcKey "0#" hContext))
        -- a whole generation: the cue is bar 1 and every later bar a step
        whole pctx prog = directionViolations pctx 2 (Prog.progLength prog - 1) prog

    it "an all-falling walk under fall1 has zero violations" $
      whole (pctxFor "3b fall1") (mkProg [P.Eb, P.D, P.C, P.Bb]) `shouldBe` 0

    it "a repeated bass, a rising bass and a tritone count against a fall spec" $
      whole (pctxFor "3b fall1") (mkProg [P.Eb, P.Eb, P.F, P.B, P.Bb]) `shouldBe` 3

    it "a rise spec mirrors, and a random pick may land on any of its choices" $
      whole (pctxFor "3b rise<3,4>") (mkProg [P.Eb, P.Ab, P.G]) `shouldBe` 1

    it "landing on the spec's own target keeps it, however far round the target lies" $ do
      -- the fifth allowed root below Eb is G: eight semitones down, so the
      -- shorter path to it runs upward
      whole (pctxFor "3b fall5") (mkProg [P.Eb, P.G]) `shouldBe` 0
      whole (pctxFor "3b fall1") (mkProg [P.Eb, P.G]) `shouldBe` 1

    it "an inverted arrival is judged on its bass, not on the movement it stores" $ do
      -- Eb major to its own first inversion: the stored movement is a pedal
      -- (the root holds) while the bass rises a third to G
      let ebOverG = H.CadenceState (H.Cadence "maj_1stInv" H.Unison (map P.mkPitchClass [0,3,8])) P.G H.FlatSpelling
          prog = Prog.fromCadenceStates [on P.Eb, ebOverG]
      whole (pctxFor "3b rise2") prog `shouldBe` 0
      whole (pctxFor "3b fall1") prog `shouldBe` 1

    it "no spec counts nothing" $
      whole (pctxFor "3b") (mkProg [P.Eb, P.Eb, P.Eb]) `shouldBe` 0

    it "an optional (?) spec counts nothing" $
      whole (pctxFor "3b fall1?") (mkProg [P.Eb, P.Eb, P.Eb]) `shouldBe` 0

    it "a rotation gives each step its own choice, and another step's target does not excuse it" $ do
      -- a bass falling by step lands on the sixth root above every time,
      -- which is the asked target on the even steps only
      let falling = mkProg [P.C, P.B, P.A, P.G, P.F, P.E, P.D, P.C]
      whole (inC "0# rise1") falling `shouldBe` 7
      whole (inC "0# rise<1 6>") falling `shouldBe` 4
      -- C to F is the fourth root below, asked for on the second step, not the first
      whole (inC "0# fall<1 4>") (mkProg [P.C, P.F, P.C, P.F]) `shouldBe` 2

    it "a regeneration is judged on the bars it wrote, in the order it wrote them" $ do
      let prog = mkProg [P.Eb, P.F, P.G, P.F, P.Eb]
      whole (pctxFor "3b fall1") prog `shouldBe` 2
      directionViolations (pctxFor "3b fall1") 4 2 prog `shouldBe` 0
      -- a range that wraps: bar 5 from bar 4, then bar 1 from bar 5
      directionViolations (pctxFor "3b fall1") 5 2 (mkProg [P.D, P.C, P.F, P.G, P.Eb]) `shouldBe` 0
      -- the rotation starts with the regeneration's first step: G to Bb is
      -- the fifth root below (its shorter path runs upward), then Bb to Ab the first
      directionViolations (pctxFor "3b fall<5 1>") 3 2 (mkProg [P.Eb, P.G, P.Bb, P.Ab]) `shouldBe` 0
      directionViolations (pctxFor "3b fall<1 5>") 3 2 (mkProg [P.Eb, P.G, P.Bb, P.Ab]) `shouldBe` 1

  describe "genJ guards (offline)" $ do
    it "genJ aliases carry JazzMode at each verbosity" $ do
      let isJazz m = case m of { JazzMode -> True; _ -> False }
      map (isJazz . _gcMode) [genJ, genJ', genJ''] `shouldBe` [True, True, True]
      _gcVerbosity genJ'' `shouldBe` Verbose

    it "seek \"none\" is refused — the jazz graph has no offline mode" $
      seek "none" genJ `shouldThrow` anyErrorCall

    it "seek \"none\" under attempt is refused BEFORE any connection (ErrorCall, not IO)" $
      seek "none" (attempt 3 8 genJ) `shouldThrow` anyErrorCall

    it "len 0 is safe for the offline families (cue-only floor, no hang)" $ do
      let start = H.initCadenceState 0 "C" [0,4,7]
      t <- seek "none" $ cue start $ len 0 $ gen
      PC.pcLength t `shouldSatisfy` (<= 1)
      e <- seek "none" $ cue start $ len 0 $ genE
      PC.pcLength e `shouldSatisfy` (<= 1)
      p <- seek "none" $ cue (H.initCadenceState 4 "E" [0,3,7]) $ len 0 $ genP Sc.VI
      PC.pcLength p `shouldSatisfy` (<= 1)

    it "genGrid has verbosity primes like every other entry point" $ do
      _gcVerbosity genGrid'  `shouldBe` Standard
      _gcVerbosity genGrid'' `shouldBe` Verbose

    it "steer clamps below at zero and defaults to 3.0" $ do
      _gcSteer genJ `shouldBe` 3.0
      _gcSteer (steer (-2) genJ) `shouldBe` 0.0
      _gcSteer (steer 8 genJ) `shouldBe` 8.0

    it "genFrom dispatches jazz-family sources to the jazz regen path" $ do
      let mini = Prog.fromCadenceStates
                   [ H.initCadenceState m "C" [0,4,7] | m <- [0, 5, 7] ]
          jazzSrc = (PC.fromProgression mini) { PC.pcFamily = PC.FJazz }
          isJazzRegen m = case m of { FromProgJ {} -> True; _ -> False }
      isJazzRegen (_gcMode (genFrom jazzSrc 2 3)) `shouldBe` True
