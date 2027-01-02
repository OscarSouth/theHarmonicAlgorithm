module Harmonic.Interface.Tidal.MotifSpec (spec) where

import Test.Hspec
import Harmonic.Interface.Tidal.Motif
import Sound.Tidal.Context
import Data.List (sort)

-- | (onset, value) of every event with an onset in [0, n), in time order.
onsets :: Time -> Pattern Int -> [(Time, Int)]
onsets n p = sort [ (start (wholeOrPart e), value e) | e <- queryArc p (Arc 0 n), eventHasOnset e ]

spec :: Spec
spec = do
  describe "retro" $ do
    it "reverses a bar written the house way, where rev leaves its order alone" $ do
      onsets 4 (retro "[0 1 2 3]/4") `shouldBe` [(0, 3), (1, 2), (2, 1), (3, 0)]
      onsets 4 (rev "[0 1 2 3]/4") `shouldBe` [(0, 0), (1, 1), (2, 2), (3, 3)]

    it "retroN spans the phrase it is given" $
      onsets 8 (retroN 8 "[0 1 2 3]/8") `shouldBe` [(0, 3), (2, 2), (4, 1), (6, 0)]

  describe "mirror" $
    it "reflects each degree about the axis" $ do
      onsets 1 (mirror 0 "0 1 2") `shouldBe` [(0, 0), (1/3, -1), (2/3, -2)]
      onsets 1 (mirror 2 "0 1 5") `shouldBe` [(0, 4), (1/3, 3), (2/3, -1)]

  describe ">:<" $
    it "samples the contour at the rhythm's onsets" $
      onsets 1 ("t f t t" >:< "0 1 2 3") `shouldBe` [(0, 0), (1/2, 2), (3/4, 3)]
