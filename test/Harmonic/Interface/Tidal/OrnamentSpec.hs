-- |
-- Module      : Harmonic.Interface.Tidal.OrnamentSpec
-- Description : Tests for the ornament row (orn), against Nandi's realisations

module Harmonic.Interface.Tidal.OrnamentSpec (spec) where

import Test.Hspec
import Data.List (sort)

import Harmonic.Interface.Tidal.Ornament
import Harmonic.Interface.Tidal.Score (inKey, degrees)
import Harmonic.Interface.Tidal.Form (iK, rh)
import qualified Harmonic.Rules.Types.Pitch as Pitch
import Harmonic.Rules.Types.ProgressionContext (Layer(..))
import Sound.Tidal.Context hiding (context)
import qualified Sound.Tidal.Context as T

-- | The notes of a pattern whose onsets fall in [0, n): (onset, offset, value).
notes :: Time -> Pattern a -> [(Time, Time, a)]
notes n pat = [ (start w, stop w, value e) | e <- queryArc pat (Arc 0 n), eventHasOnset e, Just w <- [whole e] ]

spec :: Spec
spec = describe "orn" $ do

  it "an upper-note trill on a half note is Nandi's Fig. 19, third realisation: twelve 32nds, then the main note held" $
    notes 2 (orn "tr/2" "0/2") `shouldBe`
      [ (fromIntegral j / 8, fromIntegral (j + 1) / 8, if even j then 1 else 0) | j <- [0 .. 10 :: Int] ] ++ [(11 / 8, 2, 0)]

  it "ornAt scales the figure to the crotchet: in a 2/4 bar stretched to four cycles a 32nd is 1/4 cycle" $ do
    notes 4 (ornAt 2 "tr/4" "0/4") `shouldBe` [ (2 * a, 2 * b, v) | (a, b, v) <- notes 2 (orn "tr/2" "0/2") ]
    [ b - a | (a, b, v) <- notes 8 (ornAt "<2 1>/4" "mor/4" "0/4"), v == -1 ] `shouldBe` [1 / 4, 1 / 8]

  it "a trill closes up to four notes on a short note" $
    map (\(_, _, v) -> v) (notes 1 (orn "tr*4" "0*4")) `shouldBe` concat (replicate 4 [1, 0, 1, 0])

  it "a terminated trill ends d-1 d at the end of the note, and a main-note trill starts on d" $ do
    let trt = notes 2 (orn "trt/2" "0/2")
    take 2 (reverse trt) `shouldBe` [(15 / 8, 2, 0), (14 / 8, 15 / 8, -1)]
    take 1 (notes 2 (orn "trm/2" "0/2")) `shouldBe` [(0, 1 / 8, 0)]
    last (notes 2 (orn "trm/2" "0/2")) `shouldSatisfy` (\(_, e, v) -> e == 2 && v == 0)

  it "the mordent is Fig. 28's first realisation, the turn Fig. 37's, the appoggiatura Fig. 29's, the slide Fig. 39's" $ do
    notes 2 (orn "mor/2" "0/2")  `shouldBe` [(0, 1 / 8, 0), (1 / 8, 1 / 4, -1), (1 / 4, 2, 0)]
    notes 1 (orn "turn" "0")     `shouldBe` [(0, 1 / 4, 1), (1 / 4, 1 / 2, 0), (1 / 2, 3 / 4, -1), (3 / 4, 1, 0)]
    notes 2 (orn "app/2" "0/2")  `shouldBe` [(0, 1, 1), (1, 2, 0)]
    notes 2 (orn "pdv/2" "0/2")  `shouldBe` [(0, 1, -1), (1, 2, 0)]
    notes 1 (orn "sl" "4")       `shouldBe` [(0, 1 / 4, 2), (1 / 4, 1 / 2, 3), (1 / 2, 1, 4)]
    notes 1 (orn "sld" "2")      `shouldBe` [(0, 1 / 4, 4), (1 / 4, 1 / 2, 3), (1 / 2, 1, 2)]
    sort (notes 1 (orn "acc" "0")) `shouldBe` [(0, 1 / 8, -1), (0, 1, 0)]

  it "an arpeggio spreads a chord a 16th apart, upward or downward, each note held to the end (Fig. 33)" $ do
    sort (notes 1 (orn "arp" "[0,2,4,7]"))  `shouldBe` [(0, 1, 0), (1 / 4, 1, 2), (1 / 2, 1, 4), (3 / 4, 1, 7)]
    sort (notes 1 (orn "arpd" "[0,2,4,7]")) `shouldBe` [(0, 1, 7), (1 / 4, 1, 4), (1 / 2, 1, 2), (3 / 4, 1, 0)]

  it "on a chord, a trill ornaments the highest note and holds the rest" $ do
    let ns = notes 1 (orn "mor" "[0,4]")
    [ n | n@(_, _, v) <- ns, v == 0 ] `shouldBe` [(0, 1, 0)]
    sort [ v | (_, _, v) <- ns ] `shouldBe` [0, 3, 4, 4]   -- the held 0, and 4 3 4 above it

  it "passes unmarked notes through" $
    notes 1 (orn "~ mor" "3 5") `shouldBe` [(0, 1 / 2, 3), (1 / 2, 5 / 8, 5), (5 / 8, 3 / 4, 4), (3 / 4, 1, 5)]

  it "takes the auxiliary from the key state: a trill on F-sharp goes to G in D major, G-sharp in D lydian" $ do
    let first k = take 1 [ v | (_, _, v) <- notes 1 (degrees M 0 k (orn "tr" "2")) ]
        major   = iK 120 [rh 1 1 1 (inKey Pitch.D "major")] (pure 1)
        lydian  = iK 120 [rh 1 1 1 (inKey Pitch.D "lydian")] (pure 1)
    zipWith (-) (first lydian) (first major) `shouldBe` [1]

  it "carries both words' positions, so the editor lights the sign" $ do
    [ length (contextPosition (T.context x)) | x <- take 1 (queryArc (orn "tr" "0") (Arc 0 1)) ] `shouldBe` [2]

  it "leaves the note as written under a word that is no sign" $ do
    notes 1 (orn "trill" "0") `shouldBe` notes 1 "0"
    notes 1 (orn "trill" "[0, 2, 4]") `shouldBe` notes 1 "[0, 2, 4]"
