-- |
-- Module      : Harmonic.Interface.Tidal.Devices.SymphonicSpec
-- Description : Pins the Symphonic rig: channel map, shared pizzicato, the kit, the reverb setup, the name lookup
module Harmonic.Interface.Tidal.Devices.SymphonicSpec (spec) where

import Test.Hspec
import Harmonic.Interface.Tidal.Orchestra
import Harmonic.Interface.Tidal.Devices.Symphonic
import Harmonic.Interface.Tidal.Devices.JV1010 (jv1010)
import Harmonic.Interface.Tidal.Instruments (ch)
import qualified Data.Map.Strict as Map
import Sound.Tidal.Context hiding (clip)

spec :: Spec
spec = describe "Symphonic rig (one voice per track, the piano as continuo, pizzicato on 12)" $ do
  let num v = case v of { VF x -> Just x; VN x -> Just (realToFrac (unNote x)); VI x -> Just (fromIntegral x); _ -> Nothing }
      field f e = Map.lookup f (value e) >>= num

  it "winds and horn follow the JV-1010 channels; the trombones share 6, the harp moves to 11" $
    map ($ symphonic) [rigFlute, rigOboe, rigClarinet, rigBassoon, rigHorn, rigTrombone, rigBasstrom, rigHarp, rigTimpani]
      `shouldBe` [1, 2, 3, 4, 5, 6, 6, 11, 8]

  it "every string section has a channel of its own" $
    map ($ symphonic) [rigViolin1, rigViolin2, rigViola, rigCello, rigContrabass]
      `shouldBe` [13, 14, 16, 15, 9]

  it "the continuo is the piano on 7, apart from the harp" $
    (rigContinuo symphonic, rigHarp symphonic) `shouldBe` (7, 11)

  it "pizz re-routes to channel 12; the other articulations leave the line alone" $ do
    let line = note 1 # ch (13 :: Int) :: ControlPattern
    [ field "midichan" e | e <- queryArc (line # pizz symphonic) (Arc 0 1) ] `shouldBe` [Just 11]
    [ map value (queryArc (line # art symphonic) (Arc 0 1)) | art <- [spicc, marc, legg, arco] ]
      `shouldBe` replicate 4 (map value (queryArc line (Arc 0 1)))

  it "the kit is on channel 10, inside the band its track passes (48-74)" $ do
    let voices = [rigBassdrum, rigTamtam, rigTambourine, rigTriangle, rigWoodblock, rigCrashcymbal, rigRidecymbal]
    map ($ symphonic) voices `shouldBe` map (\n -> Just (n, 10)) [48, 59, 57, 64, 74, 71, 53]
    rigSnaredrum symphonic `shouldBe` Just ((60, 60, 60, 60, 65), 10)

  it "the chime is a tubular bell, written in the bells' band above the kit (75-91)" $
    rigChimes symphonic `shouldBe` Just (86, 10)

  it "the percussion names sound" $ do
    let keys p = [ (+ 60) <$> field "note" e | e <- queryArc p (Arc 0 1) ]   -- a note is counted from middle C
    keys (bassdrum symphonic "t") `shouldBe` [Just 48]
    keys (snaredrum symphonic "x k") `shouldMatchList` [Just 60, Just 65]

  it "the setup turns the sampler's reverb (CC19) down on all sixteen channels" $ do
    let ccs p = [ (field "ctlNum" e, field "control" e, field "midichan" e) | e <- queryArc p (Arc 0 1), eventHasOnset e ]
    map fst symphonicReverb `shouldBe` [1 .. 16]
    concatMap ccs (take 1 symphonicSetup) `shouldBe` [ (Just 19, Just 0, Just (fromIntegral c)) | c <- [0 .. 15 :: Int] ]

  it "the setup then puts expression (CC11) and gain (CC7) at rest, each a step under and then at its value" $ do
    let sent p = [ (round <$> field "ctlNum" e, floor <$> field "control" e, round <$> field "midichan" e) | e <- queryArc p (Arc 0 1), eventHasOnset e ]
                 :: [(Maybe Int, Maybe Int, Maybe Int)]
    symphonicRest `shouldBe` [(11, 127), (7, 80)]
    map sent (drop 1 symphonicSetup) `shouldBe`
      [ [ (Just num, Just v, Just c) | c <- [0 .. 15] ] | (num, v) <- [(11, 126), (11, 127), (7, 79), (7, 80)] ]

  describe "rigChannel" $ do
    it "reads an instrument's channel from whichever rig is asked" $ do
      rigChannel symphonic "harp" `shouldBe` Just 11
      rigChannel jv1010 "harp" `shouldBe` Just 7
      rigChannel symphonic "continuo" `shouldBe` Just 7
      rigChannel symphonic "contrabass" `shouldBe` Just 9

    it "knows no other names" $
      rigChannel symphonic "theremin" `shouldBe` Nothing
