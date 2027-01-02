-- |
-- Module      : Harmonic.Rules.Constraints.OvertoneSpec
-- Description : Invariant tests for constructive generation
--
-- Validates that possibleTriads and overtoneSets produce ONLY valid
-- outputs, enforcing the "constructive generation" principle.

module Harmonic.Rules.Constraints.OvertoneSpec (spec) where

import Test.Hspec

import Data.List (nub)

import Harmonic.Rules.Constraints.Overtone

-------------------------------------------------------------------------------
-- Constructive Generation Invariants
-------------------------------------------------------------------------------

spec :: Spec
spec = do
  describe "possibleTriads Invariants" $ do
    
    it "every triad contains the specified root" $ do
      let triads = possibleTriads (0, [1,2,3,4,5,6,7,8,9,10,11])
      all (\t -> head t == 0) triads `shouldBe` True
    
    it "every triad has exactly 3 elements" $ do
      let triads = possibleTriads (0, [4,7,10,2])
      all (\t -> length t == 3) triads `shouldBe` True
    
    it "no duplicate pitch classes within any triad" $ do
      let triads = possibleTriads (0, [1,2,3,4,5,6,7,8,9,10,11])
      all (\t -> nub t == t) triads `shouldBe` True
    
    it "produces non-empty result from valid overtones" $ do
      let triads = possibleTriads (0, [4,7])  -- C, E, G available
      triads `shouldNotBe` []
    
    it "produces empty result when insufficient overtones" $ do
      let triads = possibleTriads (0, [4])  -- Only one overtone, need 2
      triads `shouldBe` []
    
    it "lists the two upper tones of every triad in ascending order" $ do
      let triads = possibleTriads (5, [0,4,7,9,2,11])
      triads `shouldNotBe` []
      all (isSortedAscending . drop 1) triads `shouldBe` True

    it "does not include root in overtone selections" $ do
      -- Even if root appears in overtones list, it shouldn't be doubled
      let triads = possibleTriads (0, [0,4,7,10])
      all (\t -> length (filter (== 0) t) == 1) triads `shouldBe` True
    
  describe "overtoneSets Generalization" $ do
    
    it "overtoneSets 3 produces triads" $ do
      let sets = overtoneSets 3 [0] [4,7,10,2]
      all (\s -> length s == 3) sets `shouldBe` True
    
    it "overtoneSets 4 produces tetrads" $ do
      let sets = overtoneSets 4 [0] [4,7,10,2,5]
      all (\s -> length s == 4) sets `shouldBe` True
    
    it "root is always first element" $ do
      let sets = overtoneSets 3 [5] [0,4,7,9]  -- Root = F
      all (\s -> head s == 5) sets `shouldBe` True
    
  describe "nCr Combinations" $ do
    
    it "nCr 2 [1,2,3] = [[1,2],[1,3],[2,3]]" $ do
      nCr 2 [1,2,3] `shouldMatchList` [[1,2],[1,3],[2,3]]
    
    it "nCr 0 xs = [[]] (one way to choose nothing)" $ do
      nCr 0 [1,2,3] `shouldBe` [[]]
    
    it "nCr n [] = [] when n > 0" $ do
      nCr 3 ([] :: [Int]) `shouldBe` []
    
    it "length (nCr k xs) = C(n,k)" $ do
      -- C(5,3) = 10
      length (nCr 3 [1,2,3,4,5]) `shouldBe` 10
    
  describe "annotateOvertones" $ do

    it "E2 produces B (pitch class 11)" $ do
      let result = annotateOvertones [("E", 4)] [11]
      result `shouldBe` [(11, [("E", 2)])]

    it "finds multiple sources for shared pitch class" $ do
      let result = annotateOvertones [("E", 4), ("G", 7)] [11]
      -- B(11): E + 7 = 11 → OT2, G + 4 = 11 → OT3
      result `shouldBe` [(11, [("E", 2), ("G", 3)])]

    it "returns empty sources for unproducible pitch" $ do
      let result = annotateOvertones [("E", 4)] [3]
      -- Eb(3): (3-4) mod 12 = 11, not in offsets [0,7,4]
      result `shouldBe` [(3, [])]

    it "annotates full EADG chord correctly" $ do
      let tuning = [("E",4),("A",9),("D",2),("G",7)]
          result = annotateOvertones tuning [7]
      -- G(7): D + 5? no — only G + 0 = 7 → OT1 within the OT1-OT3 domain
      result `shouldBe` [(7, [("G", 1)])]

    it "a string sounds its root, fifth and major third and nothing more, on every root" $
      mapM_ (\r -> [ (p, n) | p <- [0 .. 11], (p', srcs) <- annotateOvertones [("s", r)] [p]
                            , p' == p, (_, n) <- srcs ]
                      `shouldMatchList` [(r, 1), ((r + 7) `mod` 12, 2), ((r + 4) `mod` 12, 3)])
            [0 .. 11]

    it "a primed string is the string alone: its fundamental, shown without the prime" $ do
      annotateOvertones [("E'", 4)] [4, 11, 8] `shouldBe` [(4, [("E", 1)]), (11, []), (8, [])]
      annotateOvertones [("E'", 4), ("G", 7)] [11] `shouldBe` [(11, [("G", 3)])]

  describe "formatOvertoneAnnotationPipe" $ do
    let pcName pc = ["C","C#","D","D#","E","F","F#","G","G#","A","A#","B"] !! pc

    it "formats single source" $
      formatOvertoneAnnotationPipe [("G", 7)] [7] pcName `shouldBe` "overtones=| G: G1 | "

    it "separates sources on different strings with /" $
      formatOvertoneAnnotationPipe [("E", 4), ("G", 7)] [11] pcName `shouldBe` "overtones=| B: E2/G3 | "

    it "joins the overtone numbers of one string name with +" $
      -- E is OT1 of the e string on E and OT2 of the e string on A
      formatOvertoneAnnotationPipe [("e", 4), ("e", 9)] [4] pcName `shouldBe` "overtones=| E: e1+2 | "

    it "returns empty string for unproducible pitches" $
      formatOvertoneAnnotationPipe [("E", 4)] [3] pcName `shouldBe` ""

    it "returns empty string for empty tuning" $
      formatOvertoneAnnotationPipe [] [0, 4, 7] (\_ -> "?") `shouldBe` ""

-------------------------------------------------------------------------------
-- Helpers
-------------------------------------------------------------------------------

isSortedAscending :: Ord a => [a] -> Bool
isSortedAscending xs = and $ zipWith (<=) xs (tail xs)
