-- |
-- Module      : Harmonic.Interface.Tidal.ScoreSpec
-- Description : Tests for score mode (bars, score, inKey, degrees, dyn, ramp)

module Harmonic.Interface.Tidal.ScoreSpec (spec) where

import Test.Hspec
import Control.Exception (ErrorCall(..), evaluate)
import Data.List (isInfixOf)
import Data.Foldable (toList)

import Harmonic.Interface.Tidal.Score
import Harmonic.Interface.Tidal.Form (IK, Kinetics(..), lK, iK, rh, rh', ki)
import Harmonic.Interface.Tidal.Arranger (fromChords, flow, fuse)
import Harmonic.Interface.Tidal.Bridge (arrange, overlapF, warp)
import Harmonic.Interface.Tidal.Groove (fund)
import Harmonic.Interface.Tidal.LineHarmony (lineHarmony)
import Harmonic.Interface.Tidal.Recall (recallE, renderChart, familyWord)
import qualified Harmonic.Rules.Types.Harmony as H
import qualified Harmonic.Rules.Types.Pitch as Pitch
import qualified Harmonic.Rules.Types.Progression as Pr
import qualified Harmonic.Rules.Types.ProgressionContext as PC
import Harmonic.Rules.Types.ProgressionContext (Layer(..))
import Sound.Tidal.Context
import qualified Data.Map.Strict as Map

-- | Onsets and values of a pattern over an arc.
onsets :: Pattern a -> Arc -> [(Time, a)]
onsets pat arc = [ (start (part e), value e) | e <- queryArc pat arc, eventHasOnset e ]

-- | Absolute pitch classes of bar n of a layer.
layerPCs :: Layer -> PC.ProgressionContext -> Int -> [Int]
layerPCs lyr ctx n =
  let cs = toList (Pr.unProgression (PC.layer lyr ctx)) !! n
      r  = Pitch.unPitchClass (Pitch.pitchClass (H.stateCadenceRoot cs))
  in [ (r + Pitch.unPitchClass iv) `mod` 12 | iv <- H.cadenceIntervals (H.stateCadence cs) ]

-- | A constant performance context over a progression, one chord per bar.
constK :: PC.ProgressionContext -> IK
constK ctx = lK 1 1 ctx (slow (fromIntegral (PC.pcLength ctx) * 4) (fastcat (map pure [1 .. PC.pcLength ctx])))

-- | One state per bar, in order: the selection 'Harmonic.Interface.Tidal.Bridge.rep' makes.
rep4 :: PC.ProgressionContext -> Pattern Int
rep4 c = slow (fromIntegral (PC.pcLength c) * 4) (fastcat (map pure [1 .. PC.pcLength c]))

-- | A three-bar ostinato in the Andante's shape: one sub-bar per bar.
ostinato :: Pattern String
ostinato = "[[<~ x x> p] q r]/12"

spec :: Spec
spec = do
  describe "bars" $ do
    it "addresses 1-indexed bars of four cycles, end inclusive" $ do
      let (s, e, _) = bars 1 1 (pure 'a')
          (s', e', _) = bars 4 6 (pure 'a')
      (s, e) `shouldBe` (0, 4)
      (s', e') `shouldBe` (12, 24)

    it "runs the block on its own clock: an ostinato starts on its first sub-bar wherever it is placed" $ do
      let at17 = seqP [bars 17 19 ostinato]
      map snd (onsets at17 (Arc 64 68)) `shouldBe` ["p"]        -- bar 17: no leading x, then p
      map snd (onsets at17 (Arc 68 72)) `shouldBe` ["q"]
      map snd (onsets at17 (Arc 72 76)) `shouldBe` ["r"]

    it "counts <> alternation passes from the block entry" $ do
      let blk = seqP [bars 1 9 ostinato]
      map snd (onsets blk (Arc 0 4))  `shouldBe` ["p"]           -- pass 0: rest first
      map snd (onsets blk (Arc 12 16)) `shouldBe` ["x", "p"]     -- pass 1: x
      map snd (onsets blk (Arc 24 28)) `shouldBe` ["x", "p"]     -- pass 2: x

    it "plays nothing outside its range" $ do
      let blk = seqP [bars 2 2 (pure 'a' :: Pattern Char)]
      onsets blk (Arc 0 4) `shouldBe` []
      map fst (onsets blk (Arc 0 12)) `shouldBe` [4, 5, 6, 7]

  describe "score" $ do
    it "puts bar 1 at cycle 0 and bar 0 in the four cycles before it, keeping block order" $ do
      let sq = score [bars 0 0 (pure 'a'), bars 1 1 (pure 'b'), bars 2 2 (pure 'c')]
      onsets sq (Arc (-4) 0) `shouldBe` [(-4, 'a'), (-3, 'a'), (-2, 'a'), (-1, 'a')]
      map snd (onsets sq (Arc 0 4)) `shouldBe` "bbbb"
      map snd (onsets sq (Arc 4 8)) `shouldBe` "cccc"

  describe "the piece clock inside a block" $ do
    -- C D E F, one bar each; a form that snaps from quiet to loud at bar 3
    let ctx   = fromChords [[0,4,7], [2,6,9], [4,8,11], [5,9,0]]
        k     = constK ctx
        kf    = iK 120 [rh' 1 0.1 0.2 ctx, rh' 3 0.9 0.8 ctx, rh' 5 0.9 0.8 ctx] (rep4 ctx)   -- the form loops at its last node
        same blk bare = queryArc (score [blk]) (Arc 8 12) `shouldBe` queryArc bare (Arc 8 12)

    it "degrees in a block at bar 3 read bar 3's chord" $ do
      let line = degrees T 0 k "0 1 2 0"
      same (bars 3 3 line) line
      map snd (onsets (score [bars 3 3 line]) (Arc 8 9)) `shouldBe` [-8, -4, -1, -8]   -- E G# B

    it "arrange in a block reads the piece's chord" $ do
      let line = arrange (0,1) k (-9,9) T flow (overlapF 0) ["0 1 2"]
      same (bars 3 3 line) line

    it "the form's dynamics and kinetics in a block are the piece's" $ do
      let dynLine = segment 4 (kDynamic (fst kf))
      same (bars 3 3 dynLine) dynLine
      map snd (onsets (score [bars 3 3 dynLine]) (Arc 8 9)) `shouldBe` [0.8, 0.8, 0.8, 0.8]
      let gated = ki (0.5, 1) kf (s "x*4")
      same (bars 3 3 gated) gated
      length (queryArc (score [bars 3 3 gated]) (Arc 8 12)) `shouldBe` 16

    it "lineHarmony in a block walks the piece's bar" $ do
      let line = lineHarmony 1 k fund ["[1 2 3 4]/4"]
      same (bars 3 3 line) line

    it "nested blocks add their offsets" $ do
      let line = degrees T 0 k "0 1 2 0"
      same (bars 2 3 (score [bars 2 2 line])) line

  describe "staff / only (sections of a linear piece)" $ do
    let sounds pat = [ v | e <- queryArc pat (Arc 0 1), eventHasOnset e, Just (VS v) <- [Map.lookup "s" (value e)] ]
        piece = stack [staff "wind" (s "fl"), staff "strg" (s "vn"), s "pno", staff "solo" (staff "strg" (s "solo"))]

    it "only keeps the lines its section labels, and drops the label" $ do
      sounds (only "wind" piece) `shouldBe` ["fl"]
      sounds (only "strg" piece) `shouldBe` ["vn"]
      [ Map.member "_staff" (value e) | e <- queryArc (only "wind" piece) (Arc 0 1) ] `shouldBe` [False]

    it "the outermost label wins" $ do
      sounds (only "solo" piece) `shouldBe` ["solo"]
      "solo" `elem` sounds (only "strg" piece) `shouldBe` False

    it "an unlabelled line plays only under tutti, which plays everything" $ do
      "pno" `elem` concatMap (\n -> sounds (only n piece)) ["wind", "strg", "solo"] `shouldBe` False
      length (sounds (only "tutti" piece)) `shouldBe` 4

    it "is the identity outside a request" $
      queryArc (staff "wind" (s "fl" :: ControlPattern)) (Arc 0 2) `shouldBe` queryArc (s "fl") (Arc 0 2)

    it "survives a score block" $
      sounds (only "strg" (score [bars 1 1 piece])) `shouldBe` ["vn"]

  describe "states and warp in linear writing" $ do
    -- D major and D lydian share a tonic, so degree 3 is G in one and G# in
    -- the other: a mode change under a fixed tonic works as an accidental.
    let two   = fuse [inKey Pitch.D "major", inKey Pitch.D "lydian"]
        kOf c sel = iK 120 [rh 1 1 1 c] sel
        third k = degrees M 0 k "3"                    -- G3 (-5) or G#3 (-4), once a cycle
        notesAt pat c0 = map snd (onsets pat (Arc c0 (c0 + 1)))

    it "a single state is a key signature: any selection reads the same" $ do
      let one = inKey Pitch.D "major"
      notesAt (score [bars 5 5 (third (kOf one (warp "<1 2 3>")))]) 16
        `shouldBe` notesAt (score [bars 5 5 (third (kOf one (rep4 one)))]) 16
      notesAt (score [bars 5 5 (third (kOf one (warp "<1 2 3>")))]) 16 `shouldBe` [-5]

    it "a static selection swaps the harmony everywhere" $
      notesAt (score [bars 5 5 (third (kOf two (warp "2")))]) 16 `shouldBe` [-4]

    it "a patterned selection runs on the piece's bars, not the block's" $ do
      let blk = score [bars 2 3 (third (kOf two (warp "<1 2>")))]
      notesAt blk 4 `shouldBe` [-4]                    -- piece bar 2: state 2
      notesAt blk 8 `shouldBe` [-5]                    -- piece bar 3: state 1

    it "a rehearsal start, a block and a warp agree" $ do
      let blk = score [bars 2 3 (third (kOf two (warp "<1 2>")))]
      notesAt (fromBar 3 blk) 0 `shouldBe` notesAt blk 8

  describe "assemble" $ do
    -- bar 0 marked 0, then each bar n marked by its number
    let piece = score (bars 0 0 (pure 0) : [ bars n n (pure (round n)) | n <- [1 .. 4] ]) :: Pattern Int
        barsOf pat c0 c1 = [ v | (t, v) <- onsets pat (Arc c0 c1), t == fromIntegral (floor t :: Int), (floor t :: Int) `mod` 4 == 0 ]

    it "plays a repeat, then silence" $ do
      barsOf (assemble "|: 1-2 :| 3-4" piece) 0 32 `shouldBe` [1, 2, 1, 2, 3, 4]
      onsets (assemble "|: 1-2 :| 3-4" piece) (Arc 24 40) `shouldBe` []

    it "repeats from the start when no |: opens the repeat" $
      barsOf (assemble "1-2 :| 3 4" piece) 0 32 `shouldBe` [1, 2, 1, 2, 3, 4]

    it "plays two repeated strains, and :|: between them" $ do
      barsOf (assemble "|: 1-2 :| |: 3-4 :|" piece) 0 40 `shouldBe` [1, 2, 1, 2, 3, 4, 3, 4]
      barsOf (assemble "|: 1-2 :|: 3-4 :|" piece) 0 40 `shouldBe` [1, 2, 1, 2, 3, 4, 3, 4]

    it "plays first and second endings" $
      barsOf (assemble "|: 1-2 [1. 3] :| [2. 4]" piece) 0 32 `shouldBe` [1, 2, 3, 1, 2, 4]

    it "refuses a bar written between a first ending and its repeat sign, by name" $ do
      let stray order = evaluate (length (barsOf (assemble order piece) 0 32))
          named (ErrorCall m) = "\"4\" follows the first ending" `isInfixOf` m
      stray "|: 1-2 [1. 3] 4 :|" `shouldThrow` named
      stray "|: 1-2 [1. 3] [2. 4] :|" `shouldThrow` named

    it "the whole score once is the score" $ do
      onsets (assemble "1-4" piece) (Arc (-4) 16) `shouldBe` onsets piece (Arc (-4) 16)
      barsOf (assemble "3" piece) 0 8 `shouldBe` [3]

    it "keeps bar 0 as written" $
      onsets (assemble "3-4 1" piece) (Arc (-4) 0) `shouldBe` onsets piece (Arc (-4) 0)

    it "assembleK reads the printed bar, and the order's words in play" $ do
      let k = assembleK "|: 1-2 [1. 3] :| [2. 4]" (iK 60 [rh 1 1 1 (inKey Pitch.D "major")] (pure 1))
          at' p c = map value (queryArc (p (fst k)) (Arc c (c + 1/1000)))
      map (at' kBar . (* 4)) [0 .. 5] `shouldBe` map (pure . (* 4)) [0, 1, 2, 0, 1, 3]
      -- "|: 1-2 [1. 3] :| [2. 4]": 1-2 at 3, 3 at 11, :| at 14, 4 at 21
      map (at' kOrder . (* 4)) [0, 2, 3, 5] `shouldBe` [[[(3, 3), (14, 2)]], [[(11, 1), (14, 2)]], [[(3, 3)]], [[(21, 1)]]]

    it "an empty order plays the score, and the context, as written" $ do
      onsets (assemble "" piece) (Arc (-4) 16) `shouldBe` onsets piece (Arc (-4) 16)
      let k = assembleK "" (iK 60 [rh 1 1 1 (inKey Pitch.D "major")] (pure 1))
          at' p c = map value (queryArc (p (fst k)) (Arc c (c + 1/1000)))
      map (at' kBar . (* 4)) [0 .. 3] `shouldBe` map (pure . (* 4)) [0 .. 3]
      at' kOrder 4 `shouldBe` [[]]

    it "names a token it cannot read" $ do
      evaluate (length (onsets (assemble "|: 1-2 :| 3\x2013\&4" piece) (Arc 0 4))) `shouldThrow` anyErrorCall
      evaluate (length (onsets (assemble "4-2" piece) (Arc 0 4))) `shouldThrow` anyErrorCall

    it "a run reads the key of its printed bar" $ do
      let two  = fuse [inKey Pitch.D "major", inKey Pitch.D "lydian"]
          k    = iK 120 [rh 1 1 1 two] (warp "<1 2>")            -- printed bar 1: state 1, bar 2: state 2
          line = score [bars 1 2 (degrees M 0 k "3")]             -- G3 (-5) or G#3 (-4), once a cycle
          at c = map snd (onsets (assemble "2 1-2" line) (Arc c (c + 1)))
      map at [0, 4, 8] `shouldBe` [[-4], [-5], [-4]]

    it "assembleK gives the launcher the printed bar's key on every pass" $ do
      let two = fuse [inKey Pitch.D "major", inKey Pitch.D "lydian"]
          k   = iK 120 [rh 1 1 1 two] (warp "<1 2>")
          sel c = map snd (onsets (snd (assembleK "2 1-2" k)) (Arc c (c + 1)))
      map sel [0, 4, 8] `shouldBe` [[2], [1], [2]]

    it "keeps a held note's full length when it ends a run" $ do
      let long = score [(0, 8, slow 8 (pure 'L'))]                -- one note across bars 1 and 2
      [ (start (part e), stop (wholeOrPart e)) | e <- queryArc (assemble "|: 1-2 :|" long) (Arc 8 9), eventHasOnset e ]
        `shouldBe` [(8, 16)]

  describe "fromBar / betweenBars / loopBars" $ do
    -- bar 0 'z', then each bar n marked by its number
    let piece = score (bars 0 0 (pure 0) : [ bars n n (pure (round n)) | n <- [1 .. 8] ]) :: Pattern Int
        barsOf pat c0 c1 = [ v | (t, v) <- onsets pat (Arc c0 c1), t == fromIntegral (floor t :: Int), (floor t :: Int) `mod` 4 == 0 ]

    it "fromBar puts bar a at cycle 0 and keeps bar 0 as written" $ do
      onsets (fromBar 5 piece) (Arc (-4) 0) `shouldBe` onsets piece (Arc (-4) 0)
      barsOf (fromBar 5 piece) 0 16 `shouldBe` [5, 6, 7, 8]
      barsOf (fromBar 5 piece) 16 24 `shouldBe` []

    it "fromBar 1 is the piece itself" $
      onsets (fromBar 1 piece) (Arc (-4) 32) `shouldBe` onsets piece (Arc (-4) 32)

    it "betweenBars plays the range once and stops" $ do
      barsOf (betweenBars 3 4 piece) 0 16 `shouldBe` [3, 4]
      onsets (betweenBars 3 4 piece) (Arc 8 32) `shouldBe` []
      onsets (betweenBars 3 4 piece) (Arc (-4) 0) `shouldBe` onsets piece (Arc (-4) 0)

    it "loopBars repeats the range and never plays the bars outside it" $ do
      barsOf (loopBars 5 7 piece) 0 36 `shouldBe` [5, 6, 7, 5, 6, 7, 5, 6, 7]
      map snd (onsets (loopBars 5 7 piece) (Arc 12 16)) `shouldBe` map snd (onsets (loopBars 5 7 piece) (Arc 0 4))
      onsets (loopBars 5 7 piece) (Arc (-4) 0) `shouldBe` onsets piece (Arc (-4) 0)

    it "keeps a held note's full length across the loop seam" $ do
      let long = score [(4, 12, slow 8 (pure 'L'))]   -- one note from bar 2 through bar 3
      [ (start (part e), stop (wholeOrPart e)) | e <- queryArc (loopBars 2 2 long) (Arc 0 1), eventHasOnset e ]
        `shouldBe` [(0, 8)]

  describe "inKey" $ do
    it "D major: tonic triad on T, the major pentatonic on S, Ionian on M" $ do
      let key = inKey Pitch.D "major"
      PC.pcLength key `shouldBe` 1
      layerPCs T key 0 `shouldBe` [2, 6, 9]
      layerPCs S key 0 `shouldBe` [2, 4, 6, 9, 11]
      layerPCs M key 0 `shouldBe` [2, 4, 6, 7, 9, 11, 1]
      map (H.stateCadenceRoot . (!! 0) . toList . Pr.unProgression . flip PC.layer key) [T, S, M]
        `shouldBe` [Pitch.D, Pitch.D, Pitch.D]

    it "A minor: minor triad, the minor pentatonic rooted on A, Aeolian" $ do
      let key = inKey Pitch.A "minor"
      layerPCs T key 0 `shouldBe` [9, 0, 4]
      layerPCs S key 0 `shouldBe` [9, 0, 2, 4, 7]
      layerPCs M key 0 `shouldBe` [9, 11, 0, 2, 4, 5, 7]

    it "D dorian reads the parent key's pentatonic from D; a Locrian tonic falls back to its parent root" $ do
      layerPCs S (inKey Pitch.D "dorian") 0 `shouldBe` [2, 4, 7, 9, 0]
      layerPCs T (inKey Pitch.D "dorian") 0 `shouldBe` [2, 5, 9]
      H.stateCadenceRoot (toList (Pr.unProgression (PC.strataLayer (inKey Pitch.B "locrian"))) !! 0)
        `shouldBe` Pitch.C

    it "melodic and harmonic families take the mode's degrees 1 2 3 5 6 as the pentatonic" $
      layerPCs S (inKey Pitch.C "harmonic minor") 0 `shouldBe` [0, 2, 3, 7, 8]

    it "chromatic puts all twelve on every layer" $
      map (\l -> length (layerPCs l (inKey Pitch.C "chromatic") 0)) [T, S, M] `shouldBe` [12, 12, 12]

    it "accepts constructor names and is case-insensitive" $ do
      layerPCs M (inKey Pitch.C "LydDom") 0 `shouldBe` [0, 2, 4, 6, 7, 9, 10]
      layerPCs M (inKey Pitch.C "Major") 0 `shouldBe` layerPCs M (inKey Pitch.C "major") 0
      layerPCs M (inKey Pitch.C "lyddom") 0 `shouldBe` layerPCs M (inKey Pitch.C "LydDom") 0
      layerPCs M (inKey Pitch.C "ALTDOM") 0 `shouldBe` layerPCs M (inKey Pitch.C "AltDom") 0

    it "accepts the names the panel prints" $ do
      layerPCs M (inKey Pitch.C "Harm_Min") 0 `shouldBe` layerPCs M (inKey Pitch.C "harmonic minor") 0
      layerPCs M (inKey Pitch.C "dor_b2") 0 `shouldBe` layerPCs M (inKey Pitch.C "DorB2") 0

    it "a pentatonic rooted off the tonic is named in the key's spelling" $ do
      let sRoot key = H.stateCadenceRoot (toList (Pr.unProgression (PC.strataLayer key)) !! 0)
      sRoot (inKey Pitch.Ab "lydian")  `shouldBe` Pitch.Eb
      sRoot (inKey Pitch.Eb "lydian")  `shouldBe` Pitch.Bb
      sRoot (inKey Pitch.F "locrian")  `shouldBe` Pitch.Gb
      sRoot (inKey Pitch.C' "lydian")  `shouldBe` Pitch.G'
      sRoot (inKey Pitch.B "locrian")  `shouldBe` Pitch.C

    it "rejects an unknown name at declaration" $
      evaluate (length (show (inKey Pitch.D "majr"))) `shouldThrow` anyException

    it "rejects an unknown name as soon as the context is asked for, by name" $
      evaluate (inKey Pitch.D "majr") `shouldThrow` (\(ErrorCall m) -> "majr" `isInfixOf` m)

    it "round-trips through the recall chart" $ do
      let key = inKey Pitch.D "major"
      recallE (familyWord (PC.pcFamily key)) (renderChart key) `shouldBe` Right key

  describe "degrees" $ do
    let keyD = constK (inKey Pitch.D "major")

    it "at octave 1 reproduces the Andante degree table −14..9 on the M layer" $ do
      let degs = [-14 .. 9] :: [Int]
          expect = [-22, -20, -18, -17, -15, -13, -11, -10, -8, -6, -5, -3, -1, 1,
                    2, 4, 6, 7, 9, 11, 13, 14, 16, 18]
      map snd (onsets (degrees M 1 keyD (fastcat (map pure degs))) (Arc 0 1))
        `shouldBe` map fromIntegral expect

    it "degree 0 at octave 0 is the root at the lattice's bass register (D3)" $ do
      map snd (onsets (degrees M 0 keyD "0 7") (Arc 0 1)) `shouldBe` [-10, 2]
      map snd (onsets (degrees T 0 keyD "0 1 2 3") (Arc 0 1)) `shouldBe` [-10, -6, -3, 2]
      map snd (onsets (degrees S 0 keyD "0 4 5") (Arc 0 1)) `shouldBe` [-10, -1, 2]

    it "reads the chord current at each onset and wraps by octave" $ do
      let cg = constK (fromChords [[0, 4, 7], [7, 11, 2]])     -- C major, then G major
      map snd (onsets (degrees T 0 cg "0") (Arc 0 8)) `shouldBe` replicate 4 (-12) ++ replicate 4 (-5)
      map snd (onsets (degrees T 0 cg "-1 3") (Arc 0 1)) `shouldBe` [-17, 0]

    it "an octave chord doubles each note" $
      map snd (onsets (degrees M "[1,2]" keyD "0") (Arc 0 1)) `shouldBe` [2, 14]

  describe "dyn" $ do
    it "is the 2021 ladder, p = 0.40" $ do
      map snd (onsets (dyn "ffff fff ff f mf mp p pp ppp pppp") (Arc 0 1))
        `shouldBe` [1, 0.9, 0.75, 0.65, 0.55, 0.45, 0.40, 0.35, 0.30, 0.25]

    it "drops a mark it does not know" $
      onsets (dyn "p forte mf") (Arc 0 1) `shouldBe` [(0, 0.40), (2/3, 0.55)]

  describe "ramp" $ do
    it "is 64 ascending steps from lo towards hi over one cycle" $ do
      let vs = map snd (onsets (ramp 0.9 1.3) (Arc 0 1))
      length vs `shouldBe` 64
      take 1 vs `shouldBe` [0.9]
      and (zipWith (<) vs (drop 1 vs)) `shouldBe` True
      all (< 1.3) vs `shouldBe` True
