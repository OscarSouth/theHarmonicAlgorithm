-- |
-- Module      : Harmonic.Interface.Tidal.UtilsSpec
-- Description : Tests for the Tidal helper utilities (mono', over)
module Harmonic.Interface.Tidal.UtilsSpec (spec) where

import Test.Hspec
import Control.Exception (evaluate, ErrorCall(..))
import Data.List (isInfixOf)
import Harmonic.Interface.Tidal.Utils (mono', retrig, over, unplayable)
import Harmonic.Interface.Tidal.Instruments (pad, padbank, ch, syn, ccLevel)
import qualified Data.Map.Strict as Map
import GHC.Float (float2Double)
import Sound.Tidal.Context
  (Pattern, Time, ArcF(..), Arc, queryArc, wholeOrPart, eventHasOnset, value, stack, slow, Value(VF, VN))
import Sound.Tidal.Context (ControlPattern, Pattern(..), EventF(..), note, (#), (|+), pF)

spec :: Spec
spec = describe "mono' (latest-note priority monophony)" $ do
  let spans :: Time -> Pattern Int -> [(Time, Time, Int)]
      spans to p = [ (start w, stop w, value e)
                   | e <- queryArc p (Arc 0 to), eventHasOnset e, let w = wholeOrPart e ]

  it "truncates the earlier event at the next onset and keeps the later intact" $
    spans 1 (mono' (stack ["0", "~ 1"])) `shouldBe` [(0, 1/2, 0), (1/2, 1, 1)]

  it "keeps only the first of simultaneous onsets" $
    spans 1 (mono' (stack ["0", "1"])) `shouldBe` [(0, 1, 0)]

  it "leaves non-overlapping events untouched" $
    spans 1 (mono' "0 1 2 3") `shouldBe` [(0, 1/4, 0), (1/4, 1/2, 1), (1/2, 3/4, 2), (3/4, 1, 3)]

  it "truncates across cycle boundaries (lookahead)" $
    spans 2 (mono' (stack [slow 2 "0", "~ ~ ~ 1"]))
      `shouldBe` [(0, 3/4, 0), (3/4, 1, 1), (7/4, 2, 1)]

  it "retrig is mono'" $
    spans 1 (retrig (stack ["0", "~ 1"])) `shouldBe` spans 1 (mono' (stack ["0", "~ 1"]))

  describe "ch (a channel, counted from 1; 17 to 32 are the second port)" $ do
    let chans pat = [ Map.lookup "midichan" (value e) | e <- queryArc pat (Arc 0 2), eventHasOnset e ]
        num v = case v of { VF x -> Just x; VN x -> Just (realToFrac x); _ -> Nothing }
        on pat = map (>>= num) (chans pat)
        refused msg (ErrorCall m) = msg `isInfixOf` m
    it "puts a line on its channel, a note at a time" $
      on (note "0 1" # ch (3 :: Int)) `shouldBe` replicate 4 (Just 2)
    it "takes a channel worked out as a number, as a rig gives an instrument's" $
      let horn = 5 :: Int in on (note "0" # ch horn) `shouldBe` replicate 2 (Just 4)
    it "syn |+ n is the second port's channel n, which is channel 16 + n" $ do
      on (note "0" # ch (syn |+ 4)) `shouldBe` replicate 2 (Just 19)
      on (ch $ syn |+ 1) `shouldBe` replicate 2 (Just 16)
      on (note "0" # ch (20 :: Int)) `shouldBe` replicate 2 (Just 19)
    it "refuses the port with no channel added: ch syn |+ 4 reads as (ch syn) |+ 4" $ do
      evaluate (length (show (on (note "0" # ch syn |+ 4)))) `shouldThrow` refused "syn is a port"
      -- and the boot's sender meets it before anything is sent
      unplayable 0 (note "0" # ch syn |+ 4) >>= (`shouldSatisfy` maybe False ("syn is a port" `isInfixOf`))
    it "refuses a channel that is none" $ do
      evaluate (length (show (on (note "0" # ch (syn |+ 17))))) `shouldThrow` refused "no channel 33"
      evaluate (length (show (on (note "0" # ch (0 :: Int))))) `shouldThrow` refused "no channel 0"

  describe "ccLevel (a level as a controller value)" $ do
    it "scales 0 to 1 onto 0 to 127" $
      map ccLevel [0, 0.5, 1] `shouldBe` [0, 63.5, 127]
    it "holds a number typed past either end to the range" $
      map ccLevel [-0.2, 1.01, 200] `shouldBe` [0, 127, 127]

  describe "pad (MPC misc-sample pad, ch 12)" $ do
    let num v = case v of { VF x -> Just x; VN x -> Just (realToFrac x); _ -> Nothing }
        evs = [ value e | e <- queryArc (pad 1) (Arc 0 1), eventHasOnset e ]
    it "is pad 1 = MIDI 36 (note -24), channel 12, sustain 0.1, one per cycle" $
      case evs of
        [vm] -> do
          (Map.lookup "note" vm >>= num) `shouldBe` Just (-24)
          (Map.lookup "midichan" vm >>= num) `shouldBe` Just 11
          (Map.lookup "sustain" vm >>= num) `shouldBe` Just 0.1
        _ -> expectationFailure ("expected one onset per cycle, got " ++ show (length evs))

    it "padbank n b counts banks as sets of sixteen: padbank 1 3 = pad 33 = MIDI 68, padbank 16 1 = pad 16" $ do
      let noteOf pat = [ Map.lookup "note" (value e) >>= num | e <- queryArc pat (Arc 0 1), eventHasOnset e ]
      noteOf (padbank 1 3) `shouldBe` noteOf (pad 33)
      noteOf (padbank 1 3) `shouldBe` [Just 8]
      noteOf (padbank 16 1) `shouldBe` noteOf (pad 16)

  describe "over (a list under a 0-1 control)" $ do
    -- a control's value as it arrives: single precision, widened
    let sent :: Int -> Int -> Double
        sent i n = float2Double (fromIntegral i / fromIntegral n)
        at x xs = [ value e | e <- queryArc (over (pure x) xs) (Arc 0 1) ]
    it "a button sending n tenths or n eighths picks element n" $ do
      [ at (sent i 10) [0 .. 9 :: Int] | i <- [0 .. 9] ] `shouldBe` map pure [0 .. 9]
      [ at (sent i 8)  [0 .. 7 :: Int] | i <- [0 .. 7] ] `shouldBe` map pure [0 .. 7]
    it "1 picks the last element" $
      at 1 [0 .. 9 :: Int] `shouldBe` [9]
    it "a knob still divides its sweep evenly" $
      map (\x -> at x ['a', 'b', 'c']) [0, 0.33, 0.34, 0.66, 0.67, 0.99] `shouldBe` map pure ['a', 'a', 'b', 'b', 'c', 'c']

  describe "unplayable (a pattern asked for before it is sent)" $ do
    let line = note "0 4 7" :: ControlPattern
        broken = note (fmap (\x -> if x > 4 then error "no such degree" else x) "0 4 7") :: ControlPattern
    it "passes a pattern that plays" $
      unplayable 0 line `shouldReturn` Nothing
    it "names the error of a pattern that cannot" $
      unplayable 0 broken `shouldReturn` Just "no such degree"
    it "reaches every line of a stack, and a value no event forces" $ do
      unplayable 0 (stack [line, line, broken]) `shouldReturn` Just "no such degree"
      unplayable 0 (line # pF "amp" (pure (error "no such mark"))) `shouldReturn` Just "no such mark"
    it "asks for the cycle in play and the bar after it, wherever that is" $ do
      let late = note (fmap (\x -> if x > 40 then error "bar 11" else x) "<0 0 0 0 0 0 0 0 0 0 41>/4") :: ControlPattern
      unplayable 35 late `shouldReturn` Nothing
      unplayable 37 late `shouldReturn` Just "bar 11"
      unplayable 40 late `shouldReturn` Just "bar 11"
    it "during the count-in asks for the piece's first bar" $ do
      let third = note (fmap (\x -> if x > 4 then error "beat 3" else x) "<0 0 7 0>") :: ControlPattern
      unplayable (-4) third `shouldReturn` Just "beat 3"
    it "makes an event's own span, not only its values" $ do
      let skewed = line { query = map (\e -> e { whole = fmap (\w -> w { stop = error "no end" }) (whole e) }) . query line }
      unplayable 0 skewed `shouldReturn` Just "no end"
