-- |
-- Module      : Harmonic.Database.QuerySpec
-- Description : Tests for composer weight parsing and resolution
--
-- Validates the Phase C Query module:
--   * parseComposerWeights: String parsing formats
--   * normalizeWeights: Normalization to sum 1.0
--   * resolveWeights: Composer blend scoring

module Harmonic.Evaluation.Database.QuerySpec (spec) where

import Test.Hspec
import Test.Hspec.QuickCheck
import Test.QuickCheck

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Map.Strict (Map)
import Data.Text (Text)
import qualified Data.Text as T
import Data.List (isInfixOf)

import Harmonic.Evaluation.Database.Query
import qualified Harmonic.Rules.Types.Harmony as H
import qualified Harmonic.Rules.Types.Pitch as P

-------------------------------------------------------------------------------
-- Helper Functions
-------------------------------------------------------------------------------

-- |Check if weights sum to approximately 1.0 (within floating point tolerance)
sumsToOne :: ComposerWeights -> Bool
sumsToOne weights = 
  let total = sum (Map.elems weights)
   in abs (total - 1.0) < 0.0001 || Map.null weights

-- |The same composers with the same shares, to floating-point tolerance
approxEq :: ComposerWeights -> ComposerWeights -> Bool
approxEq want got =
  Map.keys want == Map.keys got
    && and (zipWith (\a b -> abs (a - b) < 1e-9) (Map.elems want) (Map.elems got))

-- |Check if all weights are non-negative
allPositive :: ComposerWeights -> Bool
allPositive = all (>= 0) . Map.elems

-- |Create a test Cadence using Phase B types
testCadence :: Int -> H.Cadence
testCadence n = H.Cadence ("test" ++ show n) H.Unison [P.P 0, P.P 4, P.P 7]

-------------------------------------------------------------------------------
-- Tests
-------------------------------------------------------------------------------

spec :: Spec
spec = do
  splitSpec
  describe "parseComposerWeights" $ do
    
    describe "Space-separated equal weights" $ do
      it "\"bach debussy\" -> equal 0.5/0.5" $ do
        let result = parseComposerWeights "bach debussy"
        Map.lookup "bach" result `shouldBe` Just 0.5
        Map.lookup "debussy" result `shouldBe` Just 0.5
        sumsToOne result `shouldBe` True
      
      it "\"bach\" alone -> 1.0" $ do
        let result = parseComposerWeights "bach"
        Map.lookup "bach" result `shouldBe` Just 1.0
        sumsToOne result `shouldBe` True
      
      it "\"bach debussy stravinsky\" -> equal thirds" $ do
        let result = parseComposerWeights "bach debussy stravinsky"
            expected = 1.0 / 3.0
        Map.lookup "bach" result `shouldSatisfy` maybe False (\v -> abs (v - expected) < 0.0001)
        Map.lookup "debussy" result `shouldSatisfy` maybe False (\v -> abs (v - expected) < 0.0001)
        Map.lookup "stravinsky" result `shouldSatisfy` maybe False (\v -> abs (v - expected) < 0.0001)
        sumsToOne result `shouldBe` True
    
    describe "Weighted format (colon syntax)" $ do
      it "\"bach:30 debussy:70\" -> 0.3/0.7" $ do
        let result = parseComposerWeights "bach:30 debussy:70"
        Map.lookup "bach" result `shouldBe` Just 0.3
        Map.lookup "debussy" result `shouldBe` Just 0.7
        sumsToOne result `shouldBe` True
      
      it "\"bach:1 debussy:1\" -> equal 0.5/0.5" $ do
        let result = parseComposerWeights "bach:1 debussy:1"
        Map.lookup "bach" result `shouldBe` Just 0.5
        Map.lookup "debussy" result `shouldBe` Just 0.5
        sumsToOne result `shouldBe` True
      
      it "\"bach:100\" -> 1.0" $ do
        let result = parseComposerWeights "bach:100"
        Map.lookup "bach" result `shouldBe` Just 1.0
        sumsToOne result `shouldBe` True
      
      it "\"bach:0.3 debussy:0.7\" -> already normalized" $ do
        let result = parseComposerWeights "bach:0.3 debussy:0.7"
        Map.lookup "bach" result `shouldBe` Just 0.3
        Map.lookup "debussy" result `shouldBe` Just 0.7
        sumsToOne result `shouldBe` True
    
    describe "Comma-separated format" $ do
      it "\"bach:30, debussy:70\" -> 0.3/0.7" $ do
        let result = parseComposerWeights "bach:30, debussy:70"
        Map.lookup "bach" result `shouldBe` Just 0.3
        Map.lookup "debussy" result `shouldBe` Just 0.7
        sumsToOne result `shouldBe` True
      
      it "\"bach, debussy, stravinsky\" -> equal thirds" $ do
        let result = parseComposerWeights "bach, debussy, stravinsky"
        Map.size result `shouldBe` 3
        sumsToOne result `shouldBe` True
    
    describe "Edge cases" $ do
      it "empty string -> empty map" $ do
        let result = parseComposerWeights ""
        Map.null result `shouldBe` True
      
      it "whitespace only -> empty map" $ do
        let result = parseComposerWeights "   "
        Map.null result `shouldBe` True
      
      it "extra spaces handled gracefully" $ do
        let result = parseComposerWeights "  bach   debussy  "
        Map.size result `shouldBe` 2
        sumsToOne result `shouldBe` True
      
      it "a token whose weight is not a number is left out, never read as 1" $
        parseComposerWeights "bach:abc debussy:70" `shouldBe` Map.fromList [("debussy", 1.0)]

      it "a weight may be written .3 or 30%" $ do
        parseComposerWeights "bach:.3 debussy:.7"
          `shouldSatisfy` approxEq (Map.fromList [("bach", 0.3), ("debussy", 0.7)])
        parseComposerWeights "bach:30% debussy:70%"
          `shouldSatisfy` approxEq (Map.fromList [("bach", 0.3), ("debussy", 0.7)])

      it "a zero or negative weight gives no share" $ do
        parseComposerWeights "bach:0 debussy:70" `shouldBe` Map.fromList [("debussy", 1.0)]
        parseComposerWeights "bach:-2 debussy" `shouldBe` Map.fromList [("debussy", 1.0)]

  describe "parseComposerTokens" $ do
    it "keeps the order written and the weights as typed" $
      fst (parseComposerTokens "Debussy:70, bach:30") `shouldBe` [("debussy", 70), ("bach", 30)]

    it "says which tokens it left out, and why" $ do
      let notes = snd (parseComposerTokens "bach:abc debussy:0 ravel:1:2 satie")
      length notes `shouldBe` 3
      notes `shouldSatisfy` all (\n -> take 5 n == "seek:")

    it "a weight belongs to the name before its colon however the two are spaced" $ do
      parseComposerTokens "bach: 30, debussy: 70" `shouldBe` ([("bach", 30), ("debussy", 70)], [])
      parseComposerTokens "bach :30 debussy : 70" `shouldBe` ([("bach", 30), ("debussy", 70)], [])

    it "a number standing alone is never a composer" $ do
      let (kept, notes) = parseComposerTokens "bach 30 debussy:70 .5"
      map fst kept `shouldBe` ["bach", "debussy"]
      length notes `shouldBe` 2

    it "a percent sign means hundredths, and only a finite number is a weight" $ do
      fst (parseComposerTokens "bach:30% debussy:0.7") `shouldSatisfy`
        (\ws -> map fst ws == ["bach", "debussy"] && abs (snd (head ws) - 0.3) < 1e-9)
      parseComposerTokens "bach:Infinity debussy:NaN ravel:1e2" `shouldSatisfy`
        (\(kept, notes) -> kept == [("ravel", 100)] && length notes == 2)

    it "has nothing to say about a well-formed string" $
      snd (parseComposerTokens "bach:30 debussy:70") `shouldBe` []

  describe "unmatchedNotes" $ do
    let classical = Set.fromList ["bach", "debussy"]
        jazz      = Set.fromList ["burtbacharach", "theloniousmonk"]
        notesFor  = unmatchedNotes classical jazz . Map.fromList . map (\n -> (n, 1))

    it "names a token that is in neither graph" $ do
      notesFor ["bahc"] `shouldSatisfy` (\ns -> length ns == 1 && all ("\"bahc\"" `isInfixOf`) ns)
      notesFor ["bach", "bahc", "mnok"] `shouldSatisfy` ((== 2) . length)

    it "is silent for a classical key, a jazz key and a part of a jazz key" $
      notesFor ["bach", "theloniousmonk", "monk", "bacharach"] `shouldBe` []

    it "is silent for an empty blend" $
      notesFor [] `shouldBe` []

    it "is silent for a jazz credit written with punctuation, and names a token with no letters" $ do
      notesFor ["thelonious-monk"] `shouldBe` []
      notesFor ["--"] `shouldSatisfy` ((== 1) . length)

  describe "bothCorporaNotes" $ do
    let classical = Set.fromList ["bach", "gershwin", "debussy"]
        jazz      = Set.fromList ["burtbacharach", "georgegershwin", "theloniousmonk"]
        notesFor  = bothCorporaNotes classical jazz . Map.fromList . map (\n -> (n, 1.0))

    it "names a classical composer who also sits inside a jazz credit, and the credit to write instead" $ do
      notesFor ["gershwin", "monk"] `shouldSatisfy`
        (\ns -> length ns == 1 && all (\n -> "gershwin" `isInfixOf` n && "georgegershwin" `isInfixOf` n) ns)

    it "says nothing about a name found in one corpus only" $
      notesFor ["debussy", "monk", "theloniousmonk"] `shouldBe` []

  describe "isOfflineSeek" $ do
    it "none, in any case and with any padding" $
      map isOfflineSeek ["none", "None", " none", "NONE  "] `shouldBe` replicate 4 True

    it "nothing else" $
      map isOfflineSeek ["*", "", "bach", "nonesuch"] `shouldBe` replicate 4 False

    describe "Case-insensitivity (Phase 8)" $ do
      it "\"Bach\" lower-cases the key" $ do
        let result = parseComposerWeights "Bach"
        Map.lookup "bach" result `shouldBe` Just 1.0
        Map.lookup "Bach" result `shouldBe` Nothing

      it "\"BACH\", \"bAcH\", \"bach\" all produce identical maps" $ do
        let a = parseComposerWeights "BACH"
            b = parseComposerWeights "bAcH"
            c = parseComposerWeights "bach"
        a `shouldBe` b
        b `shouldBe` c

      it "\"Bach:70 DEBUSSY:30\" -> {bach: 0.7, debussy: 0.3}" $ do
        let result = parseComposerWeights "Bach:70 DEBUSSY:30"
        Map.lookup "bach"    result `shouldBe` Just 0.7
        Map.lookup "debussy" result `shouldBe` Just 0.3
        sumsToOne result `shouldBe` True

      it "duplicate composer keys differing only by case are merged" $ do
        -- "Bach:1 BACH:2 bach:3" → all collapse to "bach"; weights summed
        -- pre-normalisation (1+2+3 = 6), then normalised to {bach: 1.0}.
        let result = parseComposerWeights "Bach:1 BACH:2 bach:3"
        Map.lookup "bach" result `shouldBe` Just 1.0
        Map.size result `shouldBe` 1

    describe "wildcard" $ do

      it "\"*\" parses to the empty blend (aggregate mode)" $
        parseComposerWeights "*" `shouldSatisfy` Map.null

      it "\" * \" (padded wildcard) parses to the empty blend" $
        parseComposerWeights " * " `shouldSatisfy` Map.null

  describe "normalizeWeights" $ do
    
    it "normalizes weights to sum 1.0" $ do
      let input = Map.fromList [("a", 25.0), ("b", 75.0)]
          result = normalizeWeights input
      Map.lookup "a" result `shouldBe` Just 0.25
      Map.lookup "b" result `shouldBe` Just 0.75
      sumsToOne result `shouldBe` True
    
    it "handles single entry" $ do
      let input = Map.fromList [("a", 50.0)]
          result = normalizeWeights input
      Map.lookup "a" result `shouldBe` Just 1.0
    
    it "preserves empty map" $ do
      let result = normalizeWeights Map.empty
      Map.null result `shouldBe` True
    
    it "handles all-zero weights (edge case)" $ do
      let input = Map.fromList [("a", 0.0), ("b", 0.0)]
          result = normalizeWeights input
      -- Should not crash, weights stay 0
      allPositive result `shouldBe` True

  describe "resolveWeights" $ do
    
    it "multiplies user blend with edge weights" $ do
      let userBlend = Map.fromList [("bach", 1.0)]
          candidates = [(testCadence 1, Map.fromList [("bach", 10.0), ("debussy", 5.0)])]
          result = resolveWeights userBlend candidates
      -- Score should be 1.0 * 10.0 = 10.0 (bach only)
      length result `shouldBe` 1
      snd (head result) `shouldBe` 10.0
    
    it "blends multiple composers" $ do
      let userBlend = Map.fromList [("bach", 0.5), ("debussy", 0.5)]
          candidates = [(testCadence 1, Map.fromList [("bach", 10.0), ("debussy", 20.0)])]
          result = resolveWeights userBlend candidates
      -- Score should be 0.5 * 10.0 + 0.5 * 20.0 = 15.0
      snd (head result) `shouldBe` 15.0
    
    it "returns 0 score for missing composer" $ do
      let userBlend = Map.fromList [("stravinsky", 1.0)]
          candidates = [(testCadence 1, Map.fromList [("bach", 10.0)])]
          result = resolveWeights userBlend candidates
      -- Stravinsky not in edge weights, so score = 0
      snd (head result) `shouldBe` 0.0
    
    it "sorts by score descending" $ do
      let userBlend = Map.fromList [("bach", 1.0)]
          candidates = [ (testCadence 1, Map.fromList [("bach", 5.0)])
                       , (testCadence 2, Map.fromList [("bach", 15.0)])
                       , (testCadence 3, Map.fromList [("bach", 10.0)])
                       ]
          result = resolveWeights userBlend candidates
      map snd result `shouldBe` [15.0, 10.0, 5.0]

    describe "empty blend (wildcard aggregate branch)" $ do

      it "scores each candidate as the sum of its edge weights" $ do
        let candidates = [ (testCadence 1, Map.fromList [("bach", 10.0), ("debussy", 5.0)])
                         , (testCadence 2, Map.fromList [("bach", 2.0)])
                         ]
            result = resolveWeights Map.empty candidates
        map snd result `shouldBe` [15.0, 2.0]

      it "sorts by aggregate score descending" $ do
        let candidates = [ (testCadence 1, Map.fromList [("a", 1.0)])
                         , (testCadence 2, Map.fromList [("a", 3.0)])
                         , (testCadence 3, Map.fromList [("a", 2.0)])
                         ]
            result = resolveWeights Map.empty candidates
        map snd result `shouldBe` [3.0, 2.0, 1.0]

      it "zero entries do not change the aggregate (sparse == dense)" $ do
        -- The invariant the sparse corpus and fetchTransitionsAggregate
        -- both rely on: dropping zero-valued composer entries leaves every
        -- wildcard score unchanged.
        let dense  = [(testCadence 1, Map.fromList [("a", 4.0), ("b", 0.0), ("c", 0.0)])]
            sparse = [(testCadence 1, Map.fromList [("a", 4.0)])]
        map snd (resolveWeights Map.empty dense) `shouldBe`
          map snd (resolveWeights Map.empty sparse)

    describe "Case-insensitive lookup (Phase 8)" $ do
      it "user blend {\"Bach\"} matches lowercase corpus edge weights" $ do
        -- Direct map (bypasses parseComposerWeights) to prove the lookup
        -- itself is case-insensitive even if the user blend was constructed
        -- manually with capitalised keys.
        let userBlend  = Map.fromList [("Bach", 1.0)]
            candidates = [(testCadence 1, Map.fromList [("bach", 5.0)])]
            result     = resolveWeights userBlend candidates
        snd (head result) `shouldBe` 5.0    -- previously: 0.0

      it "identical scores regardless of user blend key case" $ do
        let candidates = [(testCadence 1, Map.fromList [("bach", 7.0), ("debussy", 3.0)])]
            blendLow   = Map.fromList [("bach", 1.0)]
            blendMix   = Map.fromList [("Bach", 1.0)]
            blendUp    = Map.fromList [("BACH", 1.0)]
        snd (head (resolveWeights blendLow  candidates)) `shouldBe`
          snd (head (resolveWeights blendMix candidates))
        snd (head (resolveWeights blendMix  candidates)) `shouldBe`
          snd (head (resolveWeights blendUp  candidates))

      it "corpus edge weights with capitalised keys are matched by lowercase user blend" $ do
        -- Defensive: if the corpus ever stored capitalised keys (the original
        -- doc example showed this), lookup still works.
        let userBlend  = Map.fromList [("bach", 1.0)]
            candidates = [(testCadence 1, Map.fromList [("Bach", 8.0)])]
            result     = resolveWeights userBlend candidates
        snd (head result) `shouldBe` 8.0

  describe "applyComposerBlend" $ do

    it "empty blend keeps positives, drops zero-sum, sorted descending" $ do
      -- The exact contract fetchTransitionsAggregate reproduces from
      -- r.confidence without parsing r.weights.
      let candidates = [ (testCadence 1, Map.fromList [("a", 1.0)])
                       , (testCadence 2, Map.empty)              -- zero-sum: dropped
                       , (testCadence 3, Map.fromList [("a", 6.0)])
                       ]
          result = applyComposerBlend Map.empty candidates
      map snd result `shouldBe` [6.0, 1.0]

    it "filters out zero-score candidates" $ do
      let userBlend = Map.fromList [("bach", 1.0)]
          candidates = [ (testCadence 1, Map.fromList [("bach", 10.0)])
                       , (testCadence 2, Map.fromList [("debussy", 20.0)])  -- No bach
                       ]
          result = applyComposerBlend userBlend candidates
      length result `shouldBe` 1

splitSpec :: Spec
splitSpec = describe "splitSeekByCorpus" $ do
  let jazzKeys = Set.fromList ["theloniousmonk", "johncoltrane", "kennethsclarkeandtheloniousmonk", "burtbacharach", "georgegershwin"]
      classical = Set.fromList ["bach", "gershwin"]
      splitSeekByCorpus' = splitSeekByCorpus classical

  it "a classical composer's name steers, though a jazz credit contains it" $ do
    let (j, c) = splitSeekByCorpus' jazzKeys (Map.fromList [("bach", 1.0)])
    Map.null j `shouldBe` True
    Map.toList c `shouldBe` [("bach", 1.0)]

  it "without the classical key the same letters reach the jazz credit" $ do
    let (j, _) = splitSeekByCorpus Set.empty jazzKeys (Map.fromList [("bach", 1.0)])
    Map.keys j `shouldBe` ["burtbacharach"]

  it "a composer in both corpora steers by the bare name and is jazz by the full credit" $ do
    let (j, c) = splitSeekByCorpus' jazzKeys (Map.fromList [("gershwin", 0.5), ("georgegershwin", 0.5)])
    Map.toList j `shouldBe` [("georgegershwin", 1.0)]
    Map.toList c `shouldBe` [("gershwin", 1.0)]

  it "exact jazz key claims full weight on the jazz side" $ do
    let (j, c) = splitSeekByCorpus' jazzKeys (Map.fromList [("theloniousmonk", 1.0)])
    Map.toList j `shouldBe` [("theloniousmonk", 1.0)]
    Map.null c `shouldBe` True

  it "substring expands across matching keys with split weight" $ do
    let (j, _) = splitSeekByCorpus' jazzKeys (Map.fromList [("monk", 1.0)])
    Map.keys j `shouldBe` ["kennethsclarkeandtheloniousmonk", "theloniousmonk"]
    sum (Map.elems j) `shouldSatisfy` (\s -> abs (s - 1.0) < 1e-9)

  it "unmatched names land on the classical-steer side" $ do
    let (j, c) = splitSeekByCorpus' jazzKeys (Map.fromList [("debussy", 1.0)])
    Map.null j `shouldBe` True
    Map.toList c `shouldBe` [("debussy", 1.0)]

  it "mixed specs split and renormalise both halves" $ do
    let (j, c) = splitSeekByCorpus' jazzKeys
                   (Map.fromList [("coltrane", 0.5), ("debussy", 0.5)])
    Map.keys j `shouldBe` ["johncoltrane"]
    sum (Map.elems j) `shouldSatisfy` (\s -> abs (s - 1.0) < 1e-9)
    Map.toList c `shouldBe` [("debussy", 1.0)]

  it "a name is matched against jazz credits by its letters, as the credits were written" $ do
    let keys = Set.fromList ["paquitodrivera", "theloniousmonk"]
    fst (splitSeekByCorpus' keys (Map.fromList [("d'rivera", 1.0)]))
      `shouldBe` Map.fromList [("paquitodrivera", 1.0)]
    fst (splitSeekByCorpus' keys (Map.fromList [("thelonious.monk", 1.0)]))
      `shouldBe` Map.fromList [("theloniousmonk", 1.0)]

  it "a name with no letters reaches no jazz credit" $ do
    let (j, c) = splitSeekByCorpus' jazzKeys (Map.fromList [("--", 1.0)])
    Map.null j `shouldBe` True
    Map.toList c `shouldBe` [("--", 1.0)]
