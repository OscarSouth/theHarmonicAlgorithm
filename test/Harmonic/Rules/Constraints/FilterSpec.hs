-- |
-- Module      : Harmonic.Rules.Constraints.FilterSpec
-- Description : Tests for the Filter parsing module
--
-- Validates the legacy filter notation from the original README:
--
-- == Overtones/Pitch Set Filter
-- * @"E A D G"@ → overtones of bass tuning
-- * @"E'"@ → single pitch E (no overtones)
-- * @"G E' A' A#'"@ → G overtones + individual pitches E, A, A#
-- * @"*"@ → wildcard (all pitches)
--
-- == Key Filter (and Roots Filter — same unified rules)
-- * Note name: @"C"@ = single pitch C, @"Bb"@ = single pitch Bb (PC 10), @"b"@ = B note (PC 11)
-- * Numbered key sig: @"0#"@ = C major, @"1#"@ = G major, @"2b"@ = Bb major, @"4b"@
-- * @"*"@ → wildcard
--
-- == Root Notes Filter
-- * @"E F# G"@ → specific pitches (note names)
-- * @"1b"@, @"2#"@ → key signature (roots from that key)
-- * @"*"@ → wildcard

module Harmonic.Rules.Constraints.FilterSpec (spec) where

import Test.Hspec

import Data.List (sort)
import qualified Data.IntSet as IntSet

import Harmonic.Rules.Constraints.Filter

-------------------------------------------------------------------------------
-- Tests
-------------------------------------------------------------------------------

spec :: Spec
spec = do
  describe "subtraction and prime notation across all contexts" $ do
    it "\"* -C'\" removes C in the key context" $
      sort (parseKey "* -C'") `shouldBe` [1..11]

    it "\"* -Bb'\" removes Bb in the roots context" $
      sort (parseFunds "* -Bb'") `shouldBe` ([0..9] ++ [11])

    it "prime inclusion in key/roots yields single pitches, not an empty rule set" $ do
      sort (parseKey "C' E' G'") `shouldBe` [0, 4, 7]
      sort (parseFunds "C' E' G'") `shouldBe` [0, 4, 7]

    it "\"* -C'\" works in the tuning context" $
      sort (parseTuning "* -C'") `shouldBe` [1..11]

    it "tuning subtraction removes a named pitch from the expansion" $ do
      let full  = sort (parseTuning "E A D G")
          less  = sort (parseTuning "E A D G -A'")
      less `shouldBe` filter (/= 9) full

    it "the documented removal grammar agrees across overtones/key/roots" $ do
      let expected = [0..11] `del` 7
          del xs x = filter (/= x) xs
      sort (parseOvertones "* -G'") `shouldBe` expected
      sort (parseKey "* -G'")         `shouldBe` expected
      sort (parseFunds "* -G'")       `shouldBe` expected

  describe "bracketed direction specs tolerate whitespace" $ do
    it "\"fall <1,2>\" parses as a random-pick fall (the checked-in orchestrate.tidal form)" $
      parseBassDirectionSpec "1b 0b 2b fall <1,2>"
        `shouldBe` Just (BassDirectionSpec FallK [1,2] BDRandomPick False)

    it "stripDirectionToken removes the whole spaced spec from the pitch string" $
      stripDirectionToken "1b 0b 2b fall <1,2>" `shouldBe` "1b 0b 2b"

    it "\"rise <3 2 1>\" parses as a rotation" $
      parseBassDirectionSpec "* rise <3 2 1>"
        `shouldBe` Just (BassDirectionSpec RiseK [3,2,1] BDRotate False)

  describe "unrecognizedTokens (the loud-parser hook)" $ do
    it "names a typo'd note token" $
      unrecognizedTokens parseUnifiedToken False "C H G" `shouldBe` ["H"]

    it "names an out-of-range direction step in the roots context" $
      unrecognizedTokens parseUnifiedToken True "* fall7" `shouldBe` ["fall7"]

    it "names an unclosed bracket spec" $
      unrecognizedTokens parseUnifiedToken True "0# rise<1 2" `shouldBe` ["rise<1 2"]

    it "accepts every valid form silently" $ do
      unrecognizedTokens parseUnifiedToken True "0# 1b C -G' rise<1,2>" `shouldBe` []
      unrecognizedTokens parseGeneralToken False "E A D G -A' 2#" `shouldBe` []

    it "a bracket group after a pitch is its own token and keeps the pitch" $ do
      unrecognizedTokens parseUnifiedToken True "C E G <1,2>" `shouldBe` ["<1,2>"]
      sort (parseFunds (stripDirectionToken "C E G <1,2>")) `shouldBe` [0, 4, 7]

    it "names a second direction token, which nothing reads" $ do
      unrecognizedTokens parseUnifiedToken True "* rise fall2" `shouldBe` ["fall2"]
      parseBassDirectionSpec "* rise fall2" `shouldBe` Just (BassDirectionSpec RiseK [1] BDFixed False)

    it "wildcard input never warns" $
      unrecognizedTokens parseUnifiedToken False "*" `shouldBe` []

  describe "resolveRoots magic values" $ do
    it "\"key\" mirrors the key filter" $
      sort (resolveRoots "*" "0#" "key") `shouldBe` sort (parseKey "0#")

    it "\"tones\" is the key-filtered overtone set" $ do
      let ot = parseOvertones "E A D G"
          ks = parseKey "0#"
      sort (resolveRoots "E A D G" "0#" "tones")
        `shouldBe` sort (filter (`elem` ks) ot)

    it "the words combine with the grammar: subtraction, other tokens, a direction" $ do
      sort (resolveRoots "*" "1#" "key -G") `shouldBe` [0, 2, 4, 6, 9, 11]
      sort (resolveRoots "*" "0#" "tones -E'") `shouldBe` [0, 2, 5, 7, 9, 11]
      sort (resolveRoots "*" "0#" "key 1b") `shouldBe` [0, 2, 4, 5, 7, 9, 10, 11]
      sort (resolveRoots "*" "1#" (stripDirectionToken "key fall2")) `shouldBe` sort (parseKey "1#")

    it "the words are roots tokens, not typos" $ do
      unrecognizedTokens parseUnifiedToken True "key -G fall<1,2>" `shouldBe` []
      unrecognizedTokens parseUnifiedToken True "tones 2#" `shouldBe` []
      unrecognizedTokens parseUnifiedToken False "key" `shouldBe` ["key"]

    it "plain pitch strings parse as roots" $
      sort (resolveRoots "*" "*" "C G") `shouldBe` [0, 7]

  describe "Wildcard handling" $ do
    
    it "\"*\" is wildcard" $ do
      isWildcard "*" `shouldBe` True
    
    it "\"all\" is wildcard" $ do
      isWildcard "all" `shouldBe` True
    
    it "\"chr\" (chromatic) is wildcard" $ do
      isWildcard "chr" `shouldBe` True
    
    it "wildcards are case-insensitive" $ do
      isWildcard "ALL" `shouldBe` True
      isWildcard "CHR" `shouldBe` True
    
    it "non-wildcards return False" $ do
      isWildcard "C" `shouldBe` False
      isWildcard "1#" `shouldBe` False
      isWildcard "" `shouldBe` False

  describe "Overtone parsing (parseTuning)" $ do
    
    describe "Single note overtones" $ do
      it "C generates first 3 distinct overtones [0,4,7] = C,E,G" $ do
        sort (parseTuning "C") `shouldBe` [0, 4, 7]

      it "G generates [2,7,11] = G,B,D" $ do
        sort (parseTuning "G") `shouldBe` [2, 7, 11]

      it "E generates [4,8,11] = E,G#,B" $ do
        sort (parseTuning "E") `shouldBe` [4, 8, 11]
    
    it "every string gives exactly its root, fifth and major third" $
      mapM_ (\(name, r) -> sort (parseTuning name) `shouldBe` sort [r, (r + 7) `mod` 12, (r + 4) `mod` 12])
            (zip ["C","C#","D","Eb","E","F","F#","G","Ab","A","Bb","B"] [0 .. 11])

    describe "Bass tuning example (E A D G)" $ do
      it "E A D G combines overtones of all four strings" $ do
        let result = parseTuning "E A D G"
        -- E overtones: 4, 8, 11 (E, G#, B)
        -- A overtones: 9, 1, 4 (A, C#, E)
        -- D overtones: 2, 6, 9 (D, F#, A)
        -- G overtones: 7, 11, 2 (G, B, D)
        4 `elem` result `shouldBe` True   -- E
        9 `elem` result `shouldBe` True   -- A
        2 `elem` result `shouldBe` True   -- D
        7 `elem` result `shouldBe` True   -- G
    
    describe "Wildcard" $ do
      it "\"*\" returns all 12 pitch classes" $ do
        sort (parseTuning "*") `shouldBe` [0..11]
      
      it "\"all\" returns all 12 pitch classes" $ do
        sort (parseTuning "all") `shouldBe` [0..11]
    
    describe "Case insensitivity" $ do
      it "\"c\" and \"C\" give same result" $ do
        parseTuning "c" `shouldBe` parseTuning "C"
      
      it "\"e a d g\" and \"E A D G\" give same result" $ do
        parseTuning "e a d g" `shouldBe` parseTuning "E A D G"

  describe "Prime notation (single pitch, no overtones)" $ do
    
    it "C' gives just pitch class 0" $ do
      parseTuning "C'" `shouldBe` [0]
    
    it "E' gives just pitch class 4" $ do
      parseTuning "E'" `shouldBe` [4]
    
    it "A#' gives just pitch class 10" $ do
      parseTuning "A#'" `shouldBe` [10]
    
    it "Combined: G E' A' A#' (from README example)" $ do
      let result = sort $ parseTuning "G E' A' A#'"
      -- G overtones: 7, 11, 2
      -- E' = 4 (single pitch)
      -- A' = 9 (single pitch)
      -- A#' = 10 (single pitch)
      2 `elem` result `shouldBe` True   -- from G
      4 `elem` result `shouldBe` True   -- E'
      7 `elem` result `shouldBe` True   -- G root
      9 `elem` result `shouldBe` True   -- A'
      10 `elem` result `shouldBe` True  -- A#'
      11 `elem` result `shouldBe` True  -- from G

  describe "parseTuningNamed (overtone annotation support)" $ do
    it "parses EADG bass tuning with names" $
      parseTuningNamed "E A D G" `shouldBe` [("E",4),("A",9),("D",2),("G",7)]

    it "parses EAeGB cittern tuning preserving case" $
      parseTuningNamed "E A e G B" `shouldBe` [("E",4),("A",9),("e",4),("G",7),("B",11)]

    it "returns empty for wildcard" $
      parseTuningNamed "*" `shouldBe` []

    it "keeps a primed string, the string alone, with its prime" $ do
      parseTuningNamed "E' A' D' G'" `shouldBe` [("E'",4),("A'",9),("D'",2),("G'",7)]
      parseTuningNamed "E A D G'" `shouldBe` [("E",4),("A",9),("D",2),("G'",7)]

    it "a subtraction names no string" $
      parseTuningNamed "E A D G -A'" `shouldBe` [("E",4),("A",9),("D",2),("G",7)]

    it "is case-preserving for string names" $ do
      let result = parseTuningNamed "e A"
      map fst result `shouldBe` ["e","A"]

  describe "Key signature parsing (parseKey)" $ do
    
    describe "Numbered sharp key signatures" $ do
      it "\"1#\" = G major (1 sharp)" $ do
        sort (parseKey "1#") `shouldBe` [0, 2, 4, 6, 7, 9, 11]
      
      it "\"2#\" = D major (2 sharps)" $ do
        sort (parseKey "2#") `shouldBe` [1, 2, 4, 6, 7, 9, 11]
    
    describe "Numbered flat key signatures" $ do
      it "\"1b\" = F major (1 flat)" $ do
        sort (parseKey "1b") `shouldBe` [0, 2, 4, 5, 7, 9, 10]
      
      it "\"2b\" = Bb major (2 flats)" $ do
        sort (parseKey "2b") `shouldBe` [0, 2, 3, 5, 7, 9, 10]
      
      it "\"0#\" = C major (no accidentals)" $ do
        sort (parseKey "0#") `shouldBe` [0, 2, 4, 5, 7, 9, 11]
    
    describe "Note names in key context (single pitch)" $ do
      it "\"b\" = B note (PC 11), not F major" $ do
        parseKey "b" `shouldBe` [11]
      
      it "\"bb\" = Bb note (PC 10), not 2-flat key signature" $ do
        parseKey "bb" `shouldBe` [10]
      
      it "\"C\" = single pitch C (PC 0), not C major scale" $ do
        parseKey "C" `shouldBe` [0]
      
      it "\"G\" = single pitch G (PC 7), not G major scale" $ do
        parseKey "G" `shouldBe` [7]
      
      it "\"F\" = single pitch F (PC 5), not F major scale" $ do
        parseKey "F" `shouldBe` [5]
    
    describe "Wildcard" $ do
      it "\"*\" returns all 12 pitch classes" $ do
        sort (parseKey "*") `shouldBe` [0..11]

  describe "Root/Fundamentals parsing (parseFunds)" $ do
    
    describe "Note name roots" $ do
      it "\"E F# G\" gives [4, 6, 7]" $ do
        sort (parseFunds "E F# G") `shouldBe` [4, 6, 7]
      
      it "\"C\" gives [0]" $ do
        -- Note: "C" alone might be parsed as C major key
        -- For single note, use just the note name
        parseFunds "C" `shouldBe` [0]
      
      it "\"bb\" = Bb note (PC 10), not 2-flat key signature" $ do
        parseFunds "bb" `shouldBe` [10]
      
      it "\"Bb\" = Bb note (PC 10), case-insensitive" $ do
        parseFunds "Bb" `shouldBe` [10]
      
      it "\"D A G Bb F\" parses to individual pitches only (regression: C not included)" $ do
        sort (parseFunds "D A G Bb F") `shouldBe` [2, 5, 7, 9, 10]
    
    describe "Key signature roots" $ do
      it "\"1b\" gives F major scale degrees as roots" $ do
        let result = sort $ parseFunds "1b"
        result `shouldBe` [0, 2, 4, 5, 7, 9, 10]  -- F major scale
    
    describe "Wildcard" $ do
      it "\"*\" returns all 12 pitch classes" $ do
        sort (parseFunds "*") `shouldBe` [0..11]

  describe "Real-world examples from live/*.tidal" $ do
    
    it "harmonicContext \"*\" \"1#\" \"1#\" - G major tonality and roots" $ do
      -- Tonality "1#" = G major scale
      let keyPcs = sort $ parseKey "1#"
      -- G major = G A B C D E F# = [0, 2, 4, 6, 7, 9, 11]
      keyPcs `shouldBe` [0, 2, 4, 6, 7, 9, 11]
    
    it "harmonicContext \"*\" \"*\" \"2#\" - D major roots only" $ do
      let rootPcs = sort $ parseFunds "2#"
      -- D major = D E F# G A B C# = [2, 4, 6, 7, 9, 11, 1]
      rootPcs `shouldBe` [1, 2, 4, 6, 7, 9, 11]
    
    it "harmonicContext \"D A D F A Ab\" \"*\" \"*\" - specific pitches" $ do
      let pcs = sort $ parseOvertones "D A D F A Ab"
      -- D overtones, A overtones, F overtones, Ab overtones
      2 `elem` pcs `shouldBe` True   -- D
      5 `elem` pcs `shouldBe` True   -- F
      8 `elem` pcs `shouldBe` True   -- Ab
      9 `elem` pcs `shouldBe` True   -- A

  describe "Bass direction parsing" $ do

    describe "parseBassDirectionSpec" $ do
      let fixed k n      = Just (BassDirectionSpec k [n] BDFixed False)
          optFixed k n   = Just (BassDirectionSpec k [n] BDFixed True)
          rotate k ns    = Just (BassDirectionSpec k ns BDRotate False)
          randPick k ns  = Just (BassDirectionSpec k ns BDRandomPick False)
          optRotate k ns = Just (BassDirectionSpec k ns BDRotate True)

      it "detects 'fall' token" $
        parseBassDirectionSpec "* fall" `shouldBe` fixed FallK 1

      it "detects 'rise' token" $
        parseBassDirectionSpec "0# rise" `shouldBe` fixed RiseK 1

      it "treats 'rise1' as alias for 'rise'" $
        parseBassDirectionSpec "* rise1" `shouldBe` fixed RiseK 1

      it "treats 'fall1' as alias for 'fall'" $
        parseBassDirectionSpec "0# fall1" `shouldBe` fixed FallK 1

      it "returns Nothing when no direction token" $
        parseBassDirectionSpec "C E G" `shouldBe` Nothing

      it "returns Nothing for wildcard alone" $
        parseBassDirectionSpec "*" `shouldBe` Nothing

      it "is case-insensitive" $
        parseBassDirectionSpec "* FALL" `shouldBe` fixed FallK 1

      it "works with multiple pitch tokens" $
        parseBassDirectionSpec "C E G fall" `shouldBe` fixed FallK 1

      it "parses rise2" $
        parseBassDirectionSpec "* rise2" `shouldBe` fixed RiseK 2

      it "parses fall3" $
        parseBassDirectionSpec "0# fall3" `shouldBe` fixed FallK 3

      it "parses rise6" $
        parseBassDirectionSpec "* rise6" `shouldBe` fixed RiseK 6

      it "rejects rise7 (out of range)" $
        parseBassDirectionSpec "* rise7" `shouldBe` Nothing

      it "rejects rise0 (out of range)" $
        parseBassDirectionSpec "* rise0" `shouldBe` Nothing

      it "rejects rise10 (multi-digit suffix)" $
        parseBassDirectionSpec "* rise10" `shouldBe` Nothing

      it "marks bare 'rise?' as optional" $
        parseBassDirectionSpec "* rise?" `shouldBe` optFixed RiseK 1

      it "marks 'fall2?' as optional" $
        parseBassDirectionSpec "* fall2?" `shouldBe` optFixed FallK 2

      it "parses space-delimited rise<1 2> as rotate" $
        parseBassDirectionSpec "* rise<1 2>" `shouldBe` rotate RiseK [1, 2]

      it "parses space-delimited fall<3 2 1> as rotate" $
        parseBassDirectionSpec "1# 2# fall<3 2 1>" `shouldBe` rotate FallK [3, 2, 1]

      it "parses comma-delimited fall<2,3> as random pick" $
        parseBassDirectionSpec "* fall<2,3>" `shouldBe` randPick FallK [2, 3]

      it "treats mixed delimiters as random pick" $
        parseBassDirectionSpec "* rise<1 2,3>" `shouldBe` randPick RiseK [1, 2, 3]

      it "combines rotate with optional flag" $
        parseBassDirectionSpec "* rise<1 2>?" `shouldBe` optRotate RiseK [1, 2]

      it "rejects empty brackets" $
        parseBassDirectionSpec "* rise<>" `shouldBe` Nothing

      it "rejects out-of-range digit inside brackets" $
        parseBassDirectionSpec "* rise<1 7>" `shouldBe` Nothing

      it "accepts a single-element bracket" $
        parseBassDirectionSpec "* rise<4>" `shouldBe` rotate RiseK [4]

    describe "stripDirectionToken" $ do
      it "strips 'fall'" $
        stripDirectionToken "* fall" `shouldBe` "*"

      it "strips 'rise'" $
        stripDirectionToken "0# rise" `shouldBe` "0#"

      it "strips 'rise1'" $
        stripDirectionToken "0# rise1" `shouldBe` "0#"

      it "preserves string without direction" $
        stripDirectionToken "C E G" `shouldBe` "C E G"

      it "strips from multi-token string" $
        stripDirectionToken "C E G fall" `shouldBe` "C E G"

      it "handles case insensitivity" $
        stripDirectionToken "* FALL" `shouldBe` "*"

      it "strips 'rise3'" $
        stripDirectionToken "* rise3" `shouldBe` "*"

      it "strips 'fall2' from multi-token" $
        stripDirectionToken "C E G fall2" `shouldBe` "C E G"

      it "strips optional '?' tokens" $
        stripDirectionToken "0# rise?" `shouldBe` "0#"

      it "strips bracketed rotate tokens" $
        stripDirectionToken "1# 2# fall<1 2>" `shouldBe` "1# 2#"

      it "strips bracketed random-pick tokens" $
        stripDirectionToken "C E G fall<2,3>" `shouldBe` "C E G"

  describe "Bass direction helpers (the closest note: step 1)" $ do
    let cMajor = IntSet.fromList [0, 2, 4, 5, 7, 9, 11]

    describe "nthAbove 1" $ do
      it "G -> A in C major" $
        nthAbove 1 7 cMajor `shouldBe` 9

      it "B -> C (wraps around) in C major" $
        nthAbove 1 11 cMajor `shouldBe` 0

      it "C -> D in C major" $
        nthAbove 1 0 cMajor `shouldBe` 2

      it "E -> F in C major" $
        nthAbove 1 4 cMajor `shouldBe` 5

      it "single-element set returns self (pedal)" $
        nthAbove 1 5 (IntSet.singleton 5) `shouldBe` 5

    describe "nthBelow 1" $ do
      it "G -> F in C major" $
        nthBelow 1 7 cMajor `shouldBe` 5

      it "C -> B (wraps around) in C major" $
        nthBelow 1 0 cMajor `shouldBe` 11

      it "D -> C in C major" $
        nthBelow 1 2 cMajor `shouldBe` 0

      it "E -> D in C major" $
        nthBelow 1 4 cMajor `shouldBe` 2

      it "single-element set returns self (pedal)" $
        nthBelow 1 5 (IntSet.singleton 5) `shouldBe` 5

    describe "step 1 in a sparse set" $ do
      let sparse = IntSet.fromList [0, 4, 7]  -- C, E, G

      it "above C -> E" $
        nthAbove 1 0 sparse `shouldBe` 4

      it "above E -> G" $
        nthAbove 1 4 sparse `shouldBe` 7

      it "above G -> C (wraps)" $
        nthAbove 1 7 sparse `shouldBe` 0

      it "below C -> G (wraps)" $
        nthBelow 1 0 sparse `shouldBe` 7

      it "below E -> C" $
        nthBelow 1 4 sparse `shouldBe` 0

      it "below G -> E" $
        nthBelow 1 7 sparse `shouldBe` 4

  describe "nthAbove/nthBelow (step sizes)" $ do
    let cMajor = IntSet.fromList [0, 2, 4, 5, 7, 9, 11]  -- C D E F G A B
        sparse = IntSet.fromList [0, 4, 7]  -- C E G
        twoNote = IntSet.fromList [0, 2]  -- C D

    describe "nthAbove in C major" $ do
      it "step 1: C -> D" $
        nthAbove 1 0 cMajor `shouldBe` 2
      it "step 2: C -> E" $
        nthAbove 2 0 cMajor `shouldBe` 4
      it "step 3: C -> F" $
        nthAbove 3 0 cMajor `shouldBe` 5
      it "step 4: C -> G" $
        nthAbove 4 0 cMajor `shouldBe` 7
      it "step 5: C -> A" $
        nthAbove 5 0 cMajor `shouldBe` 9
      it "step 6: C -> B" $
        nthAbove 6 0 cMajor `shouldBe` 11

    describe "nthBelow in C major" $ do
      it "step 1: G -> F" $
        nthBelow 1 7 cMajor `shouldBe` 5
      it "step 2: G -> E" $
        nthBelow 2 7 cMajor `shouldBe` 4
      it "step 3: G -> D" $
        nthBelow 3 7 cMajor `shouldBe` 2

    describe "wrapping when N exceeds set size" $ do
      it "nthAbove any N in 2-note set always lands on the other note" $
        -- others = {2}, length 1. (n-1) mod 1 = 0 for all n.
        nthAbove 3 0 twoNote `shouldBe` 2
      it "nthBelow any N in 2-note set always lands on the other note" $
        nthBelow 3 2 twoNote `shouldBe` 0

    describe "nthAbove/Below in sparse set" $ do
      it "nthAbove 2: C -> G (skip E)" $
        nthAbove 2 0 sparse `shouldBe` 7
      it "nthAbove 3: C -> wraps to E (3 mod 2 = index 0 = E)" $
        -- others from 0 = {4, 7}, sorted by dist above = [4, 7]
        -- (3-1) mod 2 = 0 → sorted !! 0 = 4
        nthAbove 3 0 sparse `shouldBe` 4
      it "nthBelow 2: G -> C (skip E)" $
        nthBelow 2 7 sparse `shouldBe` 0

    describe "pedal (single element)" $ do
      it "nthAbove 3 returns self" $
        nthAbove 3 5 (IntSet.singleton 5) `shouldBe` 5
      it "nthBelow 3 returns self" $
        nthBelow 3 5 (IntSet.singleton 5) `shouldBe` 5
