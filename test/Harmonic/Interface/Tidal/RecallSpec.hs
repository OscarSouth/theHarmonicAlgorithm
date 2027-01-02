-- |
-- Module      : Harmonic.Interface.Tidal.RecallSpec
-- Description : Lossless save / recall of ProgressionContexts as chart text

module Harmonic.Interface.Tidal.RecallSpec (spec) where

import Test.Hspec
import Test.QuickCheck
import qualified Data.Sequence as Seq
import Data.Either (isLeft)
import Data.Foldable (toList)
import Data.List (isInfixOf, nub, sort, dropWhileEnd, elemIndices)

import Harmonic.Interface.Tidal.Recall (recall, recallE, renderChart, renderState, parseState, familyWord)
import Harmonic.Interface.Tidal.Arranger (fromChords)
import Harmonic.Evaluation.Analysis.KeyArea (chordscale)
import Harmonic.Rules.Types.Harmony (CadenceState(..), Cadence(..), Movement(..), EnharmonicSpelling(..), mkCadenceStatePCs, corpusFunctionality, isInversion)
import Harmonic.Rules.Types.Pitch (NoteName(..), PitchClass(..))
import Harmonic.Rules.Types.Progression (fromCadenceStates, unProgression)
import qualified Harmonic.Rules.Types.ProgressionContext as PC
import qualified Harmonic.Rules.Types.Scale as Sc

-- Round trip through the exact text 'save' prints.
roundTrip :: PC.ProgressionContext -> Either String PC.ProgressionContext
roundTrip pc = recallE (familyWord (PC.pcFamily pc)) (renderChart pc)

st :: NoteName -> Movement -> [Int] -> CadenceState
st = mkCadenceStatePCs

-- A context whose three layers differ bar by bar (what genP / genE / genJ produce).
layered :: PC.Family -> Maybe [(Sc.Tristrata, Sc.StrataLabel)] -> PC.ProgressionContext
layered fam prov = PC.ProgressionContext
  { PC.triadLayer   = fromCadenceStates [ st B (Asc (P 5)) [0,3,7],    st G (Desc (P 4)) [0,4,7] ]
  , PC.strataLayer  = fromCadenceStates [ st B Unison [0,2,3,7,10],    st G Unison [0,2,4,7,9] ]
  , PC.modeLayer    = fromCadenceStates [ st B Unison [0,2,3,5,7,8,10], st G Unison [0,2,4,5,7,9,11] ]
  , PC.pcProvenance = Seq.fromList <$> prov
  , PC.pcFamily     = fam
  }

-- Any context of a family: three layers of unrelated states, bar by bar,
-- and for a strata one a place in some walk for every bar.
genContext :: Gen PC.ProgressionContext
genContext = do
  n   <- choose (1, 6)
  fam <- elements [PC.FTriad, PC.FExtended, PC.FJazz, PC.FPoly, PC.FStrata]
  ts <- vectorOf n genState
  ss <- vectorOf n genState
  ms <- vectorOf n genState
  prov <- vectorOf n $ do
    tri <- elements Sc.validTristrata
    lab <- elements [Sc.ts1 tri, Sc.ts2 tri, Sc.ts3 tri]
    pure (tri, lab)
  pure $ PC.normalizeFamily PC.ProgressionContext
    { PC.triadLayer   = fromCadenceStates ts
    , PC.strataLayer  = fromCadenceStates ss
    , PC.modeLayer    = fromCadenceStates ms
    , PC.pcProvenance = if fam == PC.FStrata then Just (Seq.fromList prov) else Nothing
    , PC.pcFamily     = fam
    }

genState :: Gen CadenceState
genState = do
  root     <- elements [minBound .. maxBound]
  spelling <- elements [FlatSpelling, SharpSpelling]
  move     <- elements ([Unison, Tritone, Empty] ++ [ c (P n) | c <- [Asc, Desc], n <- [1..5] ])
  upper    <- sublistOf [1..11]
  name     <- elements ("" : "maj7no3" : "sus2/4no5" : "sus4_1stInv"
                        : [ corpusFunctionality (map P [0,a,b]) | a <- [1..10], b <- [a+1..11] ])
  let ivs = map P (sort (nub (0 : upper)))
  pure (CadenceState (Cadence name move ivs) root spelling)

spec :: Spec
spec = do
  describe "renderState / parseState" $ do
    it "round-trips any state (root × spelling × movement × intervals × name)" $
      forAll genState $ \cs -> parseState (renderState cs) == Right cs

    it "writes a plain lead sheet in the common case" $
      renderState (st D (Asc (P 5)) [0,3,7]) `shouldBe` "D F A min (asc 5)"

    it "appends the spelling word only when the notes cannot carry it" $ do
      renderState (CadenceState (Cadence "maj" Unison (map P [0,4,7])) C SharpSpelling)
        `shouldBe` "C E G maj (pedal) sharp"
      renderState (st Eb Unison [0,4,7]) `shouldSatisfy` (not . ("flat" `isInfixOf`))

    it "spells upper notes with the stored spelling" $
      renderState (st Db Unison [0,4,7]) `shouldBe` "Db F Ab maj (pedal)"

    it "renders an empty chord name as '-' and reads it back" $ do
      let cs = CadenceState (Cadence "" Unison (map P [0,4,7])) C FlatSpelling
      renderState cs `shouldBe` "C E G - (pedal)"
      parseState "C E G - (pedal)" `shouldBe` Right cs

    it "accepts lead's integer movement form" $
      fmap (cadenceMovement . stateCadence) (parseState "A C E min (-5)")
        `shouldBe` Right (Desc (P 5))

    it "names a bare hand-written chord through the corpus namer and defaults to pedal" $ do
      let Right cs = parseState "e g c"
      cadenceFunctionality (stateCadence cs) `shouldBe` "maj_1stInv"
      cadenceMovement (stateCadence cs) `shouldBe` Unison
      stateCadenceRoot cs `shouldBe` E

    it "stores hand-written notes in zero form whatever their order, each once" $ do
      let Right inv = parseState "E C G"
          Right dbl = parseState "C E G C"
      cadenceIntervals (stateCadence inv) `shouldBe` map P [0, 3, 8]
      isInversion (stateCadence inv) `shouldBe` True
      cadenceIntervals (stateCadence dbl) `shouldBe` map P [0, 4, 7]

    it "rejects garbage" $ do
      parseState "" `shouldSatisfy` isLeft
      parseState "C E G (sideways)" `shouldSatisfy` isLeft
      parseState "C E G maj min" `shouldSatisfy` isLeft

  describe "recall (whole contexts)" $ do
    it "round-trips a chordscale'd triad context" $
      let pc = chordscale (fromChords [[0,4,7],[5,9,0],[7,11,2],[9,0,4]])
      in roundTrip pc `shouldBe` Right pc

    it "round-trips an extended (4-note) context" $
      let pc = fromChords [[0,4,7,11],[5,9,0,4],[7,11,2,5],[9,0,4,7]]
      in (PC.pcFamily pc, roundTrip pc) `shouldBe` (PC.FExtended, Right pc)

    it "round-trips a strata context with provenance" $
      let pc = layered PC.FStrata (Just [(Sc.Tristrata Sc.I Sc.V Sc.X, Sc.V), (Sc.Tristrata Sc.II Sc.VI Sc.X, Sc.II)])
      in roundTrip pc `shouldBe` Right pc

    it "round-trips jazz and poly stamps with independent layers" $ do
      roundTrip (layered PC.FJazz Nothing) `shouldBe` Right (layered PC.FJazz Nothing)
      roundTrip (layered PC.FPoly Nothing) `shouldBe` Right (layered PC.FPoly Nothing)

    it "round-trips the empty context" $
      roundTrip mempty `shouldBe` Right mempty

    it "round-trips any context of any family, whatever its layers hold" $
      forAll genContext $ \pc -> roundTrip pc == Right pc

    it "reads a hand-written chart: notes, and % for the bar before again" $ do
      let pc    = recall "triad" ["C E G", "%", "F A C", "G B D"]
          bars  = toList (unProgression (PC.triadLayer pc))
      map (cadenceFunctionality . stateCadence) bars `shouldBe` ["maj", "maj", "maj", "maj"]
      map stateCadenceRoot bars `shouldBe` [C, C, F, G]
      -- the movement is the motion from the bar before; a repeated bar has none
      map (cadenceMovement . stateCadence) bars `shouldBe` [Unison, Unison, Asc (P 5), Asc (P 2)]

    it "hears the scale layers of a chart of chords alone" $ do
      let pc = recall "triad" ["C E G", "%", "F A C", "G B D"]
      chordscale pc `shouldBe` pc
      map (length . cadenceIntervals . stateCadence) (toList (unProgression (PC.strataLayer pc))) `shouldBe` [5, 5, 5, 5]
      map (length . cadenceIntervals . stateCadence) (toList (unProgression (PC.modeLayer pc))) `shouldBe` [7, 7, 7, 7]

    it "writes such a chart back as it was written" $ do
      let ls = ["C E G", "%", "F A C", "G B D"]
      renderChart (recall "triad" ls) `shouldBe` ls
      let jazz = ["D F A C", "G B D F", "C E G B", "%"]
      renderChart (recall "jazz" jazz) `shouldBe` jazz

    it "names a jazz chord as the jazz namer does" $
      map (cadenceFunctionality . stateCadence) (toList (unProgression (PC.triadLayer (recall "jazz" ["D F A C", "G B D F"]))))
        `shouldBe` ["m7", "7"]

    it "takes the layers of a strata chart from its walk" $ do
      let ls = ["D B C# | II-VI-X VI", "D E B  | VI-VIII-XI VI", "E G C# | VI-VIII-XI XI"]
          pc = recall "strata" ls
      PC.pcFamily pc `shouldBe` PC.FStrata
      map (length . cadenceIntervals . stateCadence) (toList (unProgression (PC.strataLayer pc))) `shouldBe` [5, 5, 5]
      map (length . cadenceIntervals . stateCadence) (toList (unProgression (PC.modeLayer pc))) `shouldBe` [7, 7, 7]
      renderChart pc `shouldBe` ls

    it "writes = for a layer that is the bar's chord, and % for a whole bar again" $ do
      let pc = fromChords [[0,4,7],[0,4,7],[5,9,0]]
      renderChart pc `shouldBe` ["C E G         | = | =", "%", "F A C (pedal) | = | ="]
      roundTrip pc `shouldBe` Right pc

    it "takes % column by column" $ do
      let pc = recall "poly" ["C E G | E G B | G B D", "F A C | % | %"]
          layer l = map (\cs -> (stateCadenceRoot cs, cadenceMovement (stateCadence cs))) (toList (unProgression (l pc)))
      layer PC.triadLayer  `shouldBe` [(C, Unison), (F, Asc (P 5))]
      layer PC.strataLayer `shouldBe` [(E, Unison), (E, Unison)]
      layer PC.modeLayer   `shouldBe` [(G, Unison), (G, Unison)]

    it "prints provenance as a fourth column in report notation" $
      let pc = layered PC.FStrata (Just [(Sc.Tristrata Sc.I Sc.V Sc.X, Sc.V), (Sc.Tristrata Sc.II Sc.VI Sc.X, Sc.II)])
      in map (last . splitBars) (renderChart pc) `shouldBe` ["I-V-X V", "II-VI-X II"]

    it "aligns the layer separators across bars" $
      let ls = renderChart (layered PC.FJazz Nothing)
      in map (elemIndices '|') ls `shouldSatisfy` ((== 1) . length . nub)

    it "errors with the bar and column on malformed text" $ do
      recallE "triad" ["C E G | C E G | C E G | I-V-X V | C E G"] `shouldSatisfy` leftContaining "bar 1"
      recallE "triad" ["C E G | C E G | C E G (nope)"] `shouldSatisfy` leftContaining "M "
      recallE "strata" ["C E G | sideways"] `shouldSatisfy` leftContaining "provenance"
      recallE "baroque" ["C E G | C E G | C E G"] `shouldSatisfy` leftContaining "unknown family"

    it "reads a chart that writes every name and movement as it always did" $
      recall "triad" [ "C Eb G min (pedal)     | C Eb G min (pedal)     | C Eb G min (pedal)"
                     , "Ab C Eb maj (pedal)    | Ab C Eb maj (pedal)    | Ab C Eb maj (pedal)"
                     , "G B D F 7 (pedal) flat | G B D F 7 (pedal) flat | G B D F 7 (pedal) flat" ]
        `shouldBe` fromChords [[0,3,7], [8,0,3], [7,11,2,5]]

    it "keeps a place in a walk to strata charts, and checks it is one" $ do
      recallE "triad" ["C E G | I-V-X I"] `shouldSatisfy` leftContaining "strata chart"
      recallE "poly" ["C E G | E G B | G B D | I-V-X I"] `shouldSatisfy` leftContaining "strata chart"
      recallE "strata" ["C E G | I-II-III II"] `shouldSatisfy` leftContaining "not a tristrata"
      recallE "strata" ["C E G | I-V-X II"] `shouldSatisfy` leftContaining "not a strata of"

    it "names an unclosed bracket" $
      recallE "triad" ["C E G (asc 5"] `shouldSatisfy` leftContaining "unclosed bracket"

    it "refuses a % with no bar before it, and a chart whose bars are not of one form" $ do
      recallE "triad" ["%", "C E G"] `shouldSatisfy` leftContaining "bar 1"
      recallE "triad" ["C E G | % | C D E F G A B"] `shouldSatisfy` leftContaining "bar 1: S "
      recallE "triad" ["C E G", "F A C | F G A C D | F G A Bb C D E"] `shouldSatisfy` leftContaining "bar 2"
      recallE "triad" ["= | C E G | C E G"] `shouldSatisfy` leftContaining "T "
      recallE "poly" ["C E G", "F A C"] `shouldSatisfy` leftContaining "T | S | M"

    it "downgrades a provenance-less strata claim, like the rest of the type" $
      PC.pcFamily (recall "strata" ["C E G | C E G | C E G"]) `shouldBe` PC.FTriad
  where
    splitBars = map (dropWhileEnd (== ' ') . dropWhile (== ' '))
              . foldr (\c (w : ws) -> if c == '|' then [] : w : ws else (c : w) : ws) [[]]
    leftContaining needle = either (needle `isInfixOf`) (const False)
