-- |
-- Module      : Harmonic.Interface.Tidal.InfoSpec
-- Description : The performer's panel: bars, harmony columns, sections

module Harmonic.Interface.Tidal.InfoSpec (spec) where

import Test.Hspec
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import Data.List (isInfixOf)

import Harmonic.Interface.Tidal.Info (infoLines, Cues(..), cuesAt, cueMessage, kineticsAt)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Sound.Osc.Fd as Osc
import Harmonic.Interface.Tidal.Score (inKey, loopBars, dyn, degrees)
import Harmonic.Interface.Tidal.Form (IK, lK, iK, rh)
import Harmonic.Interface.Tidal.Arranger (fuse)
import Harmonic.Interface.Tidal.Bridge (warp)
import Harmonic.Interface.Tidal.Orchestra (flute', violin1')
import Harmonic.Interface.Tidal.Devices.JV1010 (jv1010)
import qualified Harmonic.Rules.Types.Pitch as Pitch
import qualified Harmonic.Rules.Types.Harmony as H
import qualified Harmonic.Rules.Types.Progression as Prog
import qualified Harmonic.Rules.Types.ProgressionContext as PC
import Harmonic.Rules.Types.ProgressionContext (Layer(..))
import qualified Harmonic.Rules.Types.Scale as Sc
import Sound.Tidal.Context hiding (loop)

-- The Air's key: D major, D lydian, E harmonic minor; bar 2 turns lydian on beat 2.
air :: IK
air = iK 52 [rh 1 1 1 key] (warp "<1 [1 2 1 1] 3 1 2 1>")
  where key = fuse [inKey Pitch.D "major", inKey Pitch.D "lydian", inKey Pitch.E "harmonic minor"]

panel :: IK -> [(String, ControlPattern)] -> Time -> [String]
panel k streams = infoLines k id Nothing streams Map.empty (52 / 60)

spec :: Spec
spec = do
  describe "the bar line" $ do
    it "names the bar, the tempo, the form's levels and the loop" $ do
      head (panel air [] 4) `shouldBe` "BAR 2  | ♩ 52 | kin 1.00 → | dyn 1.00 →"
      head (infoLines air (loopBars 1 3) (Just (1, 3)) [] Map.empty (52 / 60) 8)
        `shouldBe` "BAR 3  | ♩ 52 | kin 1.00 → | dyn 1.00 → | loop 1–3"

    it "shows a form bar once a kinetic form loops past its length" $
      head (panel (iK 120 [rh 1 1 0.5 (inKey Pitch.D "major"), rh 3 1 1 (inKey Pitch.D "major")] "1") [] 20)
        `shouldSatisfy` isInfixOf "BAR 6  | ♩ 52 | form 2/2"

    it "counts the form bar from the form's exact length when it ends inside a bar" $ do
      -- a form six and a half bars long: its third pass begins on piece bar 14
      let k = iK 120 [rh 1 1 1 (inKey Pitch.D "major"), rh 7.5 1 1 (inKey Pitch.D "major")] "1"
      head (panel k [] 52) `shouldSatisfy` isInfixOf "BAR 14 | ♩ 52 | form 1/7"
      head (panel k [] 28) `shouldSatisfy` isInfixOf "BAR 8  | ♩ 52 | form 1/7"

    it "a level fed by a controller has no direction" $ do
      let k = lK (cF 0 "kin") 0.5 (inKey Pitch.D "major") "1"
      head (infoLines k id Nothing [] (Map.fromList [("kin", VF 0.7)]) 1 0)
        `shouldSatisfy` isInfixOf "kin 0.70 ·"

  describe "NOW and NEXT" $ do
    it "splits a column that changes inside the bar, repeats as //, and leaves the others whole" $
      take 2 (drop 1 (panel air [] 4)) `shouldBe`
        [ "NOW    | D maj | D penta . A penta . D penta . // | D Ionian . D Lydian . D Ionian . //"
        , "NEXT   | E min | Gb iwato                         | E Harm_Min" ]

    it "NEXT at the end of a rehearsal loop is the loop's first bar" $
      (infoLines air (loopBars 1 3) (Just (1, 3)) [] Map.empty 1 8 !! 2) `shouldBe` "NEXT   | D maj | D penta  | D Ionian"

    it "names an inverted triad on its root, not on the bass it stands over" $ do
      -- C major over E, then F major: stored on the bass, as the walk writes them
      let bar nn f ivs = H.CadenceState (H.Cadence f H.Unison (map Pitch.mkPitchClass ivs)) nn H.FlatSpelling
          pcx = PC.fromProgression (Prog.fromCadenceStates [bar Pitch.E "maj_1stInv" [0, 3, 8], bar Pitch.F "maj" [0, 4, 7]])
          k   = iK 80 [rh 1 1 1 pcx] (warp "<1 2>")
      (panel k [] 0 !! 1) `shouldSatisfy` isInfixOf "NOW    | C maj_1stInv |"
      (panel k [] 0 !! 2) `shouldSatisfy` isInfixOf "NEXT   | F maj"

    it "a change off the 1-2-3-4 grid reads complex" $ do
      let k = iK 52 [rh 1 1 1 (fuse [inKey Pitch.D "major", inKey Pitch.D "lydian"])] (warp "[1 2 2 2 2 2 2 2]")
      (panel k [] 0 !! 1) `shouldBe` "NOW    | D maj | complex | complex"

    it "the chromatic key reads chromatic" $
      take 2 (drop 1 (panel (iK 80 [rh 1 1 1 (inKey Pitch.C "chromatic")] "1") [] 0))
        `shouldBe` ["NOW    | chromatic", "NEXT   | chromatic"]

    it "a strata progression shows its tristrata and label" $ do
      let pc = (inKey Pitch.D "major") { PC.pcProvenance = Just (Seq.singleton (Sc.Tristrata Sc.I Sc.V Sc.X, Sc.V)) }
      (panel (iK 80 [rh 1 1 1 pc] "1") [] 0 !! 1) `shouldBe` "NOW    | D maj | I-V-X·V | D Ionian"

  describe "the sections" $ do
    let k = iK 52 [rh 1 1 1 (inKey Pitch.D "major")] "1"
    it "each sounding stream with its written marks, quiet to loud, and its direction" $
      last (panel k [("wind", flute' jv1010 M 1 "[mf p]" k "[0 1]"), ("strg", violin1' jv1010 M 1 "p" k "[0 ~]")] 0)
        `shouldBe` "|| wind p–mf → || strg p → ||"

    it "a line without marks shows its direction; a silent stream is left out; a stream ending falls" $ do
      let pno = note (degrees M 1 k "0") # s "thru" # amp 0.5
          ends = playFor 0 4 (violin1' jv1010 M 1 "p" k "0")
      last (panel k [("grnd", pno), ("wind", silence), ("strg", ends)] 0) `shouldBe` "|| strg p ↘ || grnd → ||"
      last (panel k [("wind", silence)] 0) `shouldBe` "|| tacet ||"

  describe "the editor's cues" $ do
    it "bar, state and the selection literal's word in play" $ do
      let c = cuesAt air id Map.empty ["strg"] 5   -- bar 2, beat 2: D lydian
      (cueBar c, cueRow c, cueState c, cueWarp c, cueSections c) `shouldBe` (2, 0, 1, [7], ["strg"])
      cueLabel c `shouldBe` ""                     -- a one-row form shows no progress

    it "a multi-row form shows the row's progress" $ do
      let k = iK 60 [rh 1 0 0 key, rh 9 1 1 key, rh 17 0 0 key] (pure 1)
          key = inKey Pitch.D "major"
          c = cuesAt k id Map.empty [] 44   -- bar 12, the second row's fourth bar
      (cueRow c, takeWhile (/= ' ') (drop 4 (cueLabel c))) `shouldBe` (1, "4/8")

  describe "the cue message" $ do
    it "sends its strings as UTF-8, as the editor decodes them" $ do
      let label = "bar 4/16 · kin 0.62 ↗ · dyn 0.40 →"
          Osc.Message _ args = cueMessage (Cues 4 1 label 0 [1] [] ["strg", "струнные"])
          texts = [ TE.decodeUtf8 b | Osc.AsciiString b <- args ]
      texts `shouldBe` map T.pack [label, "1", "", "strg струнные"]
      -- one byte a character would have left 0xB7 for the dot: not UTF-8
      [ BS.length b | Osc.AsciiString b <- take 3 args ] `shouldBe` [BS.length (TE.encodeUtf8 (T.pack label))]

  describe "where the kinetics stand" $ do
    it "a timed form is read as its position, wrapping with the form" $ do
      let k = iK 60 [rh 1 0 0 key, rh 9 1 1 key] (pure 1)   -- eight bars, 32 cycles
          key = inKey Pitch.D "major"
      map (kineticsAt k id Map.empty) [0, 16, 32, -2] `shouldBe` map (Just . Left) [0, 0.5, 0, 0]

    it "a form with no length is read as its level" $
      kineticsAt (iK 60 [rh 1 0.3 0.8 (inKey Pitch.D "major")] (pure 1)) id Map.empty 5 `shouldBe` Just (Right 0.3)

  describe "the editor's cues, before the piece" $ do
    it "before bar 1 there is no form row" $
      cueRow (cuesAt air id Map.empty [] (-2)) `shouldBe` (-1)
