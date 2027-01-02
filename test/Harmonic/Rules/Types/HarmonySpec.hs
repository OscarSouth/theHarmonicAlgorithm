-- |
-- Module      : Harmonic.Rules.Types.HarmonySpec
-- Description : Golden tests for legacy chord naming fidelity
--
-- These tests verify that nameFunc produces EXACTLY the same output
-- as the legacy MusicData.hs implementation. Any deviation breaks
-- compatibility with existing data.

module Harmonic.Rules.Types.HarmonySpec (spec) where

import Test.Hspec

import Harmonic.Rules.Types.Pitch (PitchClass(..), NoteName(..), flat, unPitchClass, pitchClass)
import Harmonic.Rules.Types.Harmony

-------------------------------------------------------------------------------
-- Golden Tests: Chord Naming
-------------------------------------------------------------------------------

spec :: Spec
spec = do
  describe "initCadenceState tones" $ do
    let stored q = cadenceIntervals (stateCadence (initCadenceState 0 "C" q))

    it "a doubled tone is one pitch class: the fifth keeps its place" $ do
      stored [0,4,7,12] `shouldBe` map P [0,4,7]
      stored [0,0,4,7]  `shouldBe` map P [0,4,7]

    it "no tones at all is an empty bar, not an error" $
      stored [] `shouldBe` []

  describe "initCadenceState movement fidelity" $ do
    let storedMv mv q = cadenceMovement (stateCadence (initCadenceState mv "C" q))

    it "root-position qualities store the requested movement (unchanged)" $ do
      storedMv 5 [0,4,7] `shouldBe` Asc (P 5)

    it "inverted qualities store the REQUESTED movement, not the detected root's" $ do
      -- each of these previously came back displaced by the inversion offset
      storedMv 5 [0,4,9]    `shouldBe` Asc (P 5)   -- min 1st inv (was asc 2)
      storedMv 3 [0,3,8]    `shouldBe` Asc (P 3)   -- maj 1st inv (was desc 1)
      storedMv (-5) [0,5,9] `shouldBe` Desc (P 5)  -- maj 2nd inv (was pedal)
      storedMv 0 [0,5,8]    `shouldBe` Unison      -- min 2nd inv (was asc 5)

  describe "toCadence (the corpus edge between two chords)" $ do
    it "moves between harmonic roots and keeps the target's intervals above its bass" $ do
      -- C to C over E: the root holds; E G C is [0,3,8] above E
      toCadence (flatTriad [0,4,7], flatTriad [4,7,0])
        `shouldBe` Cadence "maj_1stInv" Unison [P 0, P 3, P 8]
      -- C to G over B: the root falls a fourth, five semitones
      toCadence (flatTriad [0,4,7], flatTriad [11,2,7])
        `shouldBe` Cadence "maj_1stInv" (Desc (P 5)) [P 0, P 3, P 8]

  describe "inferSpelling cardinality stability" $ do
    it "adding a 9th to a C triad keeps the triad's flat spelling" $ do
      inferSpelling [0, 4, 7]    `shouldBe` FlatSpelling
      inferSpelling [0, 2, 4, 7] `shouldBe` FlatSpelling  -- Cadd9 (was sharp via sus2 entry)

  describe "Legacy nameFunc Fidelity" $ do
    
    describe "Basic Triads" $ do
      
      it "[0,4,7] -> maj (major triad)" $
        chordFunctionality (flatTriad [0,4,7]) `shouldBe` "maj"
      
      it "[0,3,7] -> min (minor triad)" $
        chordFunctionality (flatTriad [0,3,7]) `shouldBe` "min"
      
      it "[0,4,8] -> aug (augmented triad)" $
        chordFunctionality (flatTriad [0,4,8]) `shouldBe` "aug"
      
      it "[0,3,6] -> dim (diminished triad)" $
        chordFunctionality (flatTriad [0,3,6]) `shouldBe` "dim"
    
    describe "Suspended Chords" $ do
      
      it "[0,2,7] -> sus2 (root position)" $
        chordFunctionality (flatTriad [0,2,7]) `shouldBe` "sus2"
      
      it "[0,5,7] -> sus4" $
        chordFunctionality (flatTriad [0,5,7]) `shouldBe` "sus4"
      
      it "[0,2,5,7] -> sus2/4 (combined)" $
        toFunctionalityChord [P 0, P 2, P 5, P 7] `shouldBe` "sus2/4"
    
    describe "Sixth Chords" $ do
      
      it "[0,4,7,9] -> 6 (major sixth)" $
        toFunctionalityChord [P 0, P 4, P 7, P 9] `shouldBe` "6"
      
      -- Note: Legacy uses "m" not "min" for minor sixth
      it "[0,3,7,9] -> m6 (minor sixth)" $
        toFunctionalityChord [P 0, P 3, P 7, P 9] `shouldBe` "m6"
    
    describe "Seventh Chords (using toFunctionalityChord for extended harmonies)" $ do
      
      it "[0,4,7,10] -> 7 (dominant seventh, not maj7 or min7)" $
        toFunctionalityChord [P 0, P 4, P 7, P 10] `shouldBe` "7"
      
      it "[0,4,7,11] -> maj7 (major seventh)" $
        toFunctionalityChord [P 0, P 4, P 7, P 11] `shouldBe` "maj7"
      
      it "[0,3,7,10] -> m7 (minor seventh)" $
        toFunctionalityChord [P 0, P 3, P 7, P 10] `shouldBe` "m7"
    
  describe "Chord Construction" $ do
    
    it "flatTriad produces Chord with correct root" $
      chordNoteName (flatTriad [0,4,7]) `shouldBe` C
    
    it "sharpTriad uses sharp spelling" $
      chordNoteName (sharpTriad [1,5,8]) `shouldBe` C'
    
    it "flatTriad uses flat spelling" $
      chordNoteName (flatTriad [1,5,8]) `shouldBe` Db
    
  describe "Movement" $ do
    
    -- toMovement 0 7 = desc 5 (because 0→7 up = 0→7 down by 5)
    it "toMovement P 0 to P 7 = Desc P 5 (descending fifth)" $
      toMovement (P 0) (P 7) `shouldBe` Desc (P 5)
    
    -- toMovement 0 5 = asc 5 (because 0→5 up is shorter than down)
    it "toMovement P 0 to P 5 = Asc P 5 (ascending fifth)" $
      toMovement (P 0) (P 5) `shouldBe` Asc (P 5)
    
    it "toMovement P 0 to P 0 = Unison (no movement)" $
      toMovement (P 0) (P 0) `shouldBe` Unison
    
    it "toMovement P 0 to P 6 = Tritone" $
      toMovement (P 0) (P 6) `shouldBe` Tritone
    
    it "fromMovement . toMovement preserves interval" $ do
      let mv = toMovement (P 0) (P 7)
      -- Desc 5 → 12 - 5 = 7
      fromMovement mv `shouldBe` P 7
    
    describe "Edge cases crossing 0/12 boundary" $ do
      
      -- Non-zero starting points
      it "toMovement P 10 to P 2 = Asc P 4 (crosses 0)" $
        toMovement (P 10) (P 2) `shouldBe` Asc (P 4)
      
      it "toMovement P 2 to P 10 = Desc P 4 (crosses 0 backwards)" $
        toMovement (P 2) (P 10) `shouldBe` Desc (P 4)
      
      it "toMovement P 11 to P 1 = Asc P 2 (B to C#)" $
        toMovement (P 11) (P 1) `shouldBe` Asc (P 2)
      
      it "toMovement P 1 to P 11 = Desc P 2 (C# to B)" $
        toMovement (P 1) (P 11) `shouldBe` Desc (P 2)
      
      -- Tritone from non-zero
      it "toMovement P 3 to P 9 = Tritone (Eb to A)" $
        toMovement (P 3) (P 9) `shouldBe` Tritone
      
      -- Unison at non-zero
      it "toMovement P 7 to P 7 = Unison (G to G)" $
        toMovement (P 7) (P 7) `shouldBe` Unison
      
      -- fromMovement round-trip for non-zero start
      it "fromMovement preserves interval for P 5 to P 10" $ do
        let mv = toMovement (P 5) (P 10)  -- F to Bb = Asc 5
        -- The movement distance is 5, so fromMovement returns P 5
        -- But we need to check interval: (5 + fromMovement mv) `mod` 12 == 10
        (5 + unPitchClass (fromMovement mv)) `mod` 12 `shouldBe` 10
    
  describe "State Types" $ do
    
    it "CadenceState preserves root information" $ do
      let cs = initCadenceState 5 "C" [0,4,7]
      stateCadenceRoot cs `shouldBe` C
    
    it "fromCadenceState produces valid Chord" $ do
      let cs = initCadenceState 0 "G" [0,4,7]
      let chord = fromCadenceState cs
      chordNoteName chord `shouldBe` G
    
  describe "Normal and Prime Form" $ do
    
    it "normalForm of major triad is [0,4,7]" $ do
      let nf = normalForm [P 0, P 4, P 7]
      map unPitchClass nf `shouldBe` [0,4,7]
    
    it "primeForm is transposition-invariant" $ do
      let pf1 = primeForm [P 0, P 4, P 7]
      let pf2 = primeForm [P 5, P 9, P 0]  -- F major = same structure
      pf1 `shouldBe` pf2
    
    -- primeForm returns the more compact inversion
    it "primeForm of major triad is [0,3,7] (minor is more compact)" $ do
      let pf = primeForm [P 0, P 4, P 7]
      map unPitchClass pf `shouldBe` [0,3,7]
    
  describe "Inversions" $ do
    
    -- flatTriad/toTriad report the harmonic root of an inverted triad, not
    -- its bass, and name the inversion with a suffix.
    
    describe "Inversions correctly identify root and add suffix" $ do
      
      -- C major inversions: now correctly reports C as root with inversion suffix
      it "[4,7,0] (C major 1st inv) reports C as root with _1stInv suffix" $ do
        let chord = flatTriad [4,7,0]
        chordNoteName chord `shouldBe` C
        chordFunctionality chord `shouldBe` "maj_1stInv"
      
      it "[7,0,4] (C major 2nd inv) reports C as root with _2ndInv suffix" $ do
        let chord = flatTriad [7,0,4]
        chordNoteName chord `shouldBe` C
        chordFunctionality chord `shouldBe` "maj_2ndInv"
      
      it "[3,7,0] (C minor 1st inv) reports C as root with _1stInv suffix" $ do
        let chord = flatTriad [3,7,0]
        chordNoteName chord `shouldBe` C
        chordFunctionality chord `shouldBe` "min_1stInv"
    
    describe "Root position chords correctly identify root" $ do
      
      -- These SHOULD work correctly
      it "[0,4,7] correctly identifies C as root" $
        chordNoteName (flatTriad [0,4,7]) `shouldBe` C
      
      it "[7,11,2] correctly identifies G as root" $
        chordNoteName (flatTriad [7,11,2]) `shouldBe` G
      
      it "[10,2,5] correctly identifies Bb as root" $
        chordNoteName (flatTriad [10,2,5]) `shouldBe` Bb
      
      it "[6,9,1] correctly identifies F# as root" $
        chordNoteName (sharpTriad [6,9,1]) `shouldBe` F'
    
    describe "Functionality detection correctly identifies chord quality" $ do
      
      -- With correct inversion detection, chord quality is determined from the actual chord
      it "[4,7,0] (C major 1st inv) is correctly identified as major" $ do
        -- E-G-C is C major in 1st inversion
        let chord = flatTriad [4,7,0]
        chordFunctionality chord `shouldBe` "maj_1stInv"
      
      it "[8,0,4] is detected as augmented (symmetric)" $ do
        -- Augmented triads are symmetric, any rotation is equivalent
        let chord = flatTriad [8,0,4]
        chordFunctionality chord `shouldBe` "aug"
      
      -- Diminished in root position
      it "[0,3,6] is detected as diminished" $ do
        let chord = flatTriad [0,3,6]
        chordFunctionality chord `shouldBe` "dim"
    
    describe "normalForm preserves inversional equivalence" $ do
      
      it "all C major inversions have same normalForm" $ do
        let root = normalForm [P 0, P 4, P 7]
        let first = normalForm [P 4, P 7, P 0]
        let second = normalForm [P 7, P 0, P 4]
        root `shouldBe` first
        first `shouldBe` second
      
      it "all G minor inversions have same normalForm" $ do
        let root = normalForm [P 7, P 10, P 2]   -- G-Bb-D
        let first = normalForm [P 10, P 2, P 7]  -- Bb-D-G
        let second = normalForm [P 2, P 7, P 10] -- D-G-Bb
        root `shouldBe` first
        first `shouldBe` second
    
    describe "inversions function generates all rotations" $ do
      
      it "inversions of major triad produces 3 forms" $ do
        let invs = inversions [P 0, P 4, P 7]
        length invs `shouldBe` 3
      
      it "each inversion is in zero form" $ do
        let invs = inversions [P 0, P 4, P 7]
        all (\ps -> unPitchClass (head ps) == 0) invs `shouldBe` True

  describe "isInversion" $ do

    it "root position major [0,4,7] is not an inversion" $
      isInversion (Cadence "maj" Unison [P 0, P 4, P 7]) `shouldBe` False

    it "root position minor [0,3,7] is not an inversion" $
      isInversion (Cadence "min" Unison [P 0, P 3, P 7]) `shouldBe` False

    it "1st inversion major [0,3,8] is an inversion" $
      isInversion (Cadence "maj" Unison [P 0, P 3, P 8]) `shouldBe` True

    it "2nd inversion major [0,5,9] is an inversion" $
      isInversion (Cadence "maj" Unison [P 0, P 5, P 9]) `shouldBe` True

    it "1st inversion minor [0,4,9] is an inversion" $
      isInversion (Cadence "min" Unison [P 0, P 4, P 9]) `shouldBe` True

    it "2nd inversion minor [0,5,8] is an inversion" $
      isInversion (Cadence "min" Unison [P 0, P 5, P 8]) `shouldBe` True

    it "sus2 [0,2,7] is not an inversion" $
      isInversion (Cadence "sus2" Unison [P 0, P 2, P 7]) `shouldBe` False

    it "7sus4no5 [0,5,10] is not an inversion" $
      isInversion (Cadence "7sus4no5" Unison [P 0, P 5, P 10]) `shouldBe` False

    it "1st inversion dim [0,3,9] is an inversion" $
      isInversion (Cadence "dim" Unison [P 0, P 3, P 9]) `shouldBe` True

    it "2nd inversion dim [0,6,9] is an inversion" $
      isInversion (Cadence "dim" Unison [P 0, P 6, P 9]) `shouldBe` True

    it "root position sus4 [0,5,7] is not an inversion" $
      isInversion (Cadence "sus4" Unison [P 0, P 5, P 7]) `shouldBe` False

    it "root position dim [0,3,6] is not an inversion" $
      isInversion (Cadence "dim" Unison [P 0, P 3, P 6]) `shouldBe` False

    it "unrecognized pattern [0,1,6] is not an inversion" $
      isInversion (Cadence "" Unison [P 0, P 1, P 6]) `shouldBe` False

  describe "mkCadenceStatePCs (non-truncating constructor)" $ do

    it "preserves all four intervals" $ do
      let cs = mkCadenceStatePCs Eb Unison [0,3,7,10]
      cadenceIntervals (stateCadence cs) `shouldBe` [P 0, P 3, P 7, P 10]

    it "names 4-note content with the chord namer" $ do
      let cs = mkCadenceStatePCs Eb Unison [0,3,7,10]
      cadenceFunctionality (stateCadence cs) `shouldBe` "m7"

    it "names triad content with the triad namer" $ do
      let cs = mkCadenceStatePCs C Unison [0,4,7]
      cadenceFunctionality (stateCadence cs) `shouldBe` "maj"

    it "inserts the root interval when missing and dedupes mod 12" $ do
      let cs = mkCadenceStatePCs C Unison [4,7,16,10]
      cadenceIntervals (stateCadence cs) `shouldBe` [P 0, P 4, P 7, P 10]

    it "flat root name implies flat spelling" $ do
      let cs = mkCadenceStatePCs Eb Unison [0,3,7,10]
      stateSpelling cs `shouldBe` FlatSpelling

  describe "movement frames (what a graph movement measures)" $ do
    let onBass nn name mv f = CadenceState (Cadence name mv (map P f)) nn FlatSpelling
        cMaj      = onBass C "maj" Unison [0,4,7]
        allMoves  = Unison : Tritone : [ m (P n) | m <- [Asc, Desc], n <- [1 .. 5] ]
        land frame prev cad =
          CadenceState cad (flat (arrivalBass frame prev cad)) FlatSpelling

    it "the inversion offset is the one the chord namer's inversion detection reads" $
      mapM_ (\(f, b) ->
               pitchClass (chordNoteName (fromCadenceState (onBass (flat (P b)) "x" Unison f)))
                 `shouldBe` P b + inversionOffset (map P f))
            [ (f, b) | f <- threeToneForms, b <- [0, 4, 9] ]

    it "is nonzero for exactly the six inversion forms" $
      [ f | f <- threeToneForms, inversionOffset (map P f) /= P 0 ]
        `shouldBe` [[0,3,8],[0,3,9],[0,4,9],[0,5,8],[0,5,9],[0,6,9]]

    it "C major followed by ( pedal -> maj_1stInv ) is C over E in the root frame" $ do
      let firstInv = Cadence "maj_1stInv" Unison [P 0, P 3, P 8]
          landed   = land RootMotion cMaj firstInv
      arrivalBass RootMotion cMaj firstInv `shouldBe` P 4
      -- E G C: the same triad, its third in the bass
      chordNoteName (fromCadenceState landed) `shouldBe` C
      -- the bass frame carries the bass instead, and lands on Ab over C
      arrivalBass BassMotion cMaj firstInv `shouldBe` P 0

    it "places the textbook inversion idioms where the corpus recorded them" $ do
      let cOverE = onBass E "maj_1stInv" Unison [0,3,8]
          cOverG = onBass G "maj_2ndInv" Unison [0,5,9]
          bDimD  = onBass D "dim_1stInv" Unison [0,3,9]
      -- I6 to IV: root up a fourth, bass E to F
      arrivalBass RootMotion cOverE (Cadence "maj" (Asc (P 5)) [P 0, P 4, P 7]) `shouldBe` P 5
      -- I to V6: root down a fourth to G, B in the bass
      arrivalBass RootMotion cMaj (Cadence "maj_1stInv" (Desc (P 5)) [P 0, P 3, P 8]) `shouldBe` P 11
      -- cadential six-four to V: root C to G over a held bass G
      arrivalBass RootMotion cOverG (Cadence "maj" (Desc (P 5)) [P 0, P 4, P 7]) `shouldBe` P 7
      -- vii°6 to I: root B to C, bass D to C
      arrivalBass RootMotion bDimD (Cadence "maj" (Asc (P 1)) [P 0, P 4, P 7]) `shouldBe` P 0

    it "movementBetween is the inverse of arrivalBass, in both frames and for every form" $
      mapM_ (\frame ->
        [ movementBetween frame prev (land frame prev (Cadence "y" mv (map P g)))
        | f <- threeToneForms, g <- threeToneForms, mv <- allMoves
        , let prev = onBass D "x" Unison f ]
          `shouldSatisfy` (== concat [ allMoves | _ <- threeToneForms, _ <- threeToneForms ]))
        [RootMotion, BassMotion]

    it "the two frames agree wherever neither chord is an inversion" $
      [ arrivalBass RootMotion cMaj (Cadence "y" mv (map P g))
          == arrivalBass BassMotion cMaj (Cadence "y" mv (map P g))
      | g <- threeToneForms, inversionOffset (map P g) == P 0, mv <- allMoves ]
        `shouldSatisfy` and

    it "a larger chord is read through its walk triad" $
      -- C Eb Ab Bb walks as Ab major over C, so its root is Ab
      frameRoot RootMotion (mkCadenceStatePCs C Unison [0,3,8,10]) `shouldBe` P 8

  describe "walkTriadCadence / walkTriadState (corpus-shaped walk projection)" $ do

    it "is identity for triad cadences" $ do
      let cad = Cadence "maj" Unison [P 0, P 4, P 7]
      walkTriadCadence cad `shouldBe` cad

    it "a triad keeps its tones and movement and takes the name the corpus stores" $
      mapM_ (\f -> let ivs = map P f
                   in walkTriadCadence (Cadence "x" (Asc (P 2)) ivs)
                        `shouldBe` Cadence (corpusFunctionality ivs) (Asc (P 2)) ivs)
            threeToneForms

    it "names the eight forms the modern namer spells differently as the graph does" $
      [ cadenceFunctionality (walkTriadCadence (Cadence "x" Unison (map P f)))
      | f <- [[0,2,7],[0,3,8],[0,3,9],[0,4,9],[0,5,8],[0,5,9],[0,5,10],[0,6,9]] ]
        `shouldBe` [ "sus4_1stInv", "maj_1stInv", "dim_1stInv", "min_1stInv"
                   , "min_2ndInv", "maj_2ndInv", "sus4_2ndInv", "dim_2ndInv" ]

    it "a hand-typed inversion and a jazz-named triad show as graph keys" $ do
      show (stateCadence (walkTriadState (mkCadenceStatePCs E (Asc (P 5)) [0,3,8])))
        `shouldBe` "( asc 5 -> maj_1stInv )"
      show (walkTriadCadence (Cadence "m" Unison [P 0, P 3, P 7])) `shouldBe` "( pedal -> min )"

    it "projects a dominant 7th to its rooted major triad" $ do
      let cad = Cadence "7" Unison [P 0, P 4, P 7, P 10]
      cadenceIntervals (walkTriadCadence cad) `shouldBe` [P 0, P 4, P 7]
      cadenceFunctionality (walkTriadCadence cad) `shouldBe` "maj"

    it "reinterprets dim+added-P5 as minor ([0,3,6,7] -> [0,3,7])" $ do
      let cad = Cadence "" Unison [P 0, P 3, P 6, P 7]
      cadenceIntervals (walkTriadCadence cad) `shouldBe` [P 0, P 3, P 7]

    it "preserves movement, root, and spelling" $ do
      let cs  = mkCadenceStatePCs Eb (Desc (P 5)) [0,3,7,10]
          cs' = walkTriadState cs
      cadenceMovement (stateCadence cs') `shouldBe` Desc (P 5)
      stateCadenceRoot cs' `shouldBe` Eb
      stateSpelling cs' `shouldBe` stateSpelling cs

    it "projected cadence shows as a corpus-shaped graph key" $ do
      let cs = mkCadenceStatePCs C (Asc (P 2)) [0,3,7,10]
      show (stateCadence (walkTriadState cs)) `shouldBe` "( asc 2 -> min )"

-------------------------------------------------------------------------------
-- Helper
-------------------------------------------------------------------------------

-- Every zero-form set of three pitch classes: the 55 forms the corpus names.
threeToneForms :: [[Int]]
threeToneForms = [ [0, a, b] | a <- [1 .. 11], b <- [a + 1 .. 11] ]
