-- |
-- Module      : Harmonic.Rules.Constraints.Filter
-- Description : Pitch class set filtering using legacy notation
--
-- This module implements the parsing and filtering system from the legacy
-- Overtone.hs, for TidalCycles. Key and root filters take numbered
-- signatures; a note name is a single pitch, never a key.
--
-- == Academic Lineage
--
-- /The Harmonic Algorithm/ (South, 2016), Section One: the three tuning
-- systems EAeGB (Electric Contrabass Cittern), EAeGC (with B\/C re-tuner),
-- and EADG (standard bass). The overtone series mapping
-- @[0, 7, 4, 10, 2]@ (root, P5, M3, m7, M2) is the equal-temperament
-- approximation of the first five unique partials; the filters take the
-- first three (root, P5, M3).
--
-- == Filter Notation
--
-- === Overtones\/Pitch Set Filter
-- Limits harmonic choices to pitches within a specified set.
--
-- * Fundamental pitches (derives overtones): @"E A D G"@ (bass tuning)
-- * Individual pitches with prime: @"E'"@ @"A'"@ @"A#'"@
-- * Combined: @"G E' A' A#'"@ (G overtones + E, A, A# pitches)
-- * Wildcard: @"*"@ (all pitches)
--
-- === Key Filter
-- Removes pitches not in the specified key.
-- Note names yield a /single pitch class/; numbered key sigs yield a /major scale/.
--
-- * Note name: @"C"@ = only pitch C, @"Bb"@ = only pitch Bb (PC 10)
-- * Numbered key sig: @"0#"@ = C major, @"1#"@ = G major, @"2b"@ = Bb major, @"4b"@
-- * Wildcard: @"*"@ (no key filtering)
--
-- === Root Notes Filter
-- Limits bass notes to specified pitch classes or key.
-- Uses the same unified rules as the key filter.
--
-- * Note name: @"E"@ @"F#"@ @"Bb"@ → individual pitches @[4, 6, 10]@
-- * Numbered key sig: @"1b"@ = F major roots, @"2#"@ = D major roots
-- * Wildcard: @"*"@ (all roots)
--
-- == Pitch Removal with '-' Operator
--
-- All parsing functions support pitch removal using the @-@ prefix:
--
-- * @"C E -E'"@ → (C overtones ∪ E overtones) \\ {E pitch}
-- * @"1b 2# -G"@ → (F major ∪ D major) \\ {G}
-- * @"* -C' -F#'"@ → All pitches except C and F#
--
-- === Context-Specific Behavior
--
-- * __Overtones__: note name generates overtone series; prime notation gives single pitch
-- * __Key__: note name = single pitch; numbered sig = major key scale
-- * __Roots__: same as Key (unified rules)
--
-- === Order of Operations
--
-- 1. Union all positive tokens
-- 2. Union all negative tokens
-- 3. Subtract: positive \\ negative
--
-- === Invalid Tokens
--
-- A token no branch recognises parses to nothing (a live set must not
-- crash on a typo), but is NOT silent: 'unrecognizedTokens' names it and
-- the Builder prints a @⚠@ warning once per generation. Prime notation
-- and subtraction behave identically in every context (overtones, key,
-- roots, tuning) — all four route through one shared parser core.
--
-- === Edge Cases
--
-- * @"*"@ → all pitches (wildcard shortcut)
-- * @"* -C'"@ → all except C
-- * @"-*"@ → empty set (no includes)
-- * @"-C -D"@ → empty set (no includes)
-- * @"C -C"@ → empty set (self-cancellation)

module Harmonic.Rules.Constraints.Filter
  ( -- * Parsing Functions (Text versions)
    parseOvertones
  , parseKey
  , parseFunds
  , parseTuning
  , resolveRoots

    -- * Parsing Functions (String versions for Tidal)
  , overtones
  , key
  , funds
  , tuning
  , wildcard

    -- * Wildcard
  , isWildcard

    -- * Bass Direction
  , BassDirection(..)
  , BassDirectionSpec(..)
  , BDKind(..)
  , BDSelector(..)
  , parseBassDirectionSpec
  , stripDirectionToken
  , nthAbove
  , nthBelow

    -- * Internal (for testing)
  , unrecognizedTokens
  , parseUnifiedToken
  , parseGeneralToken
  , partitionTokens
  , noteNameToPitchClass

    -- * Overtone Annotation Support
  , parseTuningNamed
  ) where

import qualified Data.Char as Char
import qualified Data.Text as T
import           Data.Text (Text)
import           Data.List (nub, sort, sortBy, partition, (\\))
import           Data.Maybe (mapMaybe)
import qualified Data.IntSet as IntSet

import           Harmonic.Rules.Constraints.Overtone (overtoneOffsets)

-------------------------------------------------------------------------------
-- Types
-------------------------------------------------------------------------------

-- | A pitch class as a plain integer, 0-11.
type PCInt = Int

-------------------------------------------------------------------------------
-- Wildcard Handling
-------------------------------------------------------------------------------

-- |Check if a filter string is a wildcard (matches everything)
isWildcard :: Text -> Bool
isWildcard t = T.toLower (T.strip t) `elem` wildcardWords

-- |The words that stand for every pitch class, as a whole filter or as
-- one of its tokens.
wildcardWords :: [Text]
wildcardWords = ["*", "all", "chr"]

-- |The chromatic set (all 12 pitch classes)
chromaticSet :: [PCInt]
chromaticSet = [0..11]

-------------------------------------------------------------------------------
-- Overtone Generation
-------------------------------------------------------------------------------

-- |The overtones of a fundamental pitch class, the three of
-- 'Harmonic.Rules.Constraints.Overtone.overtoneOffsets' (root, P5, M3):
-- C (0) gives [0, 7, 4] = C, G, E.
overtoneSeries :: PCInt -> [PCInt]
overtoneSeries root = map ((`mod` 12) . (+ root)) overtoneOffsets

-- |Generate pitches from a major key (Ionian mode)
-- Given a position on the circle of fifths (0 = C, 1 = G, -1 = F, etc.)
keyPitches :: Int -> [PCInt]
keyPitches fifths = sort $ nub $ map ((`mod` 12) . (+ fifths * 7)) [0, 2, 4, 5, 7, 9, 11]

-------------------------------------------------------------------------------
-- Parsing: Tuning\/Overtones
-------------------------------------------------------------------------------

-- |Parse a tuning string preserving string names for overtone annotation.
-- Case is preserved for string identification (uppercase = lower octave,
-- lowercase = higher octave per thesis convention).
--
-- Examples:
--   @"E A D G"@ → @[("E",4), ("A",9), ("D",2), ("G",7)]@
--   @"E A e G B"@ → @[("E",4), ("A",9), ("e",4), ("G",7), ("B",11)]@
--   @"E' A' D' G'"@ → @[("E'",4), ("A'",9), ("D'",2), ("G'",7)]@ (each
--   string alone: the prime stays on the name, and
--   'Harmonic.Rules.Constraints.Overtone.annotateOvertones' reads it)
--   @"*"@ → @[]@ (wildcard has no named strings)
--
-- A subtraction (@-A'@) names no string: it removes a pitch, not a string.
parseTuningNamed :: Text -> [(String, Int)]
parseTuningNamed input
  | isWildcard input = []
  | otherwise = mapMaybe parseNamedToken (T.words input)
  where
    parseNamedToken tok =
      let name = maybe tok id (T.stripSuffix "'" tok)
      in case noteNameToPitchClass name of
           Just pc -> Just (T.unpack tok, pc)
           Nothing -> Nothing

-- |Map note names to pitch classes
-- Handles: c, c#, db, d, d#, eb, e, f, f#, gb, g, g#, ab, a, a#, bb, b
-- Also: b# = c, cb = b, etc.
noteNameToPitchClass :: Text -> Maybe PCInt
noteNameToPitchClass t = case T.toLower t of
  "c"   -> Just 0;  "b#"  -> Just 0;  "dbb" -> Just 0
  "c#"  -> Just 1;  "db"  -> Just 1;  "b##" -> Just 1
  "d"   -> Just 2;  "c##" -> Just 2;  "ebb" -> Just 2
  "d#"  -> Just 3;  "eb"  -> Just 3;  "fbb" -> Just 3
  "e"   -> Just 4;  "d##" -> Just 4;  "fb"  -> Just 4
  "f"   -> Just 5;  "e#"  -> Just 5;  "gbb" -> Just 5
  "f#"  -> Just 6;  "gb"  -> Just 6;  "e##" -> Just 6
  "g"   -> Just 7;  "f##" -> Just 7;  "abb" -> Just 7
  "g#"  -> Just 8;  "ab"  -> Just 8
  "a"   -> Just 9;  "g##" -> Just 9;  "bbb" -> Just 9
  "a#"  -> Just 10; "bb"  -> Just 10; "cbb" -> Just 10
  "b"   -> Just 11; "a##" -> Just 11; "cb"  -> Just 11
  _     -> Nothing

-------------------------------------------------------------------------------
-- Parsing: Key Signatures
-------------------------------------------------------------------------------

-- |Parse a key filter string.
--
-- Formats:
--   * Note name: @"C"@, @"Bb"@, @"F#"@ → single pitch class
--   * Numbered key sig: @"0#"@ = C major, @"1#"@ = G major, @"2b"@ = Bb major
--   * Wildcard: @"*"@
--   * Removal: @"1b -G"@ (F major minus G), @"* -C'"@ (all minus C)
parseKey :: Text -> [PCInt]
parseKey = parseWithTokens parseUnifiedToken

-- |Shared include\/exclude shape of every filter parser: wildcard guard,
-- then 'partitionTokens' and the given per-token parser on both sides.
-- One body means subtraction and prime notation cannot diverge between
-- contexts again.
parseWithTokens :: (Text -> [PCInt]) -> Text -> [PCInt]
parseWithTokens tokParse input
  | isWildcard input = chromaticSet
  | otherwise =
      let (includes, excludes) = partitionTokens input
          includePcs = unique $ concatMap tokParse includes
          excludePcs = unique $ concatMap tokParse excludes
      in includePcs \\ excludePcs

-- |Token parser shared by every context, given what a bare note name
-- yields. A wildcard word is every pitch class, a primed note name (@E'@)
-- one pitch class, a numbered key signature its major scale. One body
-- means subtraction and prime notation cannot differ between contexts.
tokenWith :: (PCInt -> [PCInt]) -> Text -> [PCInt]
tokenWith noteName token
  | T.null token = []
  | token `elem` wildcardWords = chromaticSet
  | Just base <- T.stripSuffix "'" token = maybe [] pure (noteNameToPitchClass base)
  | Just pc <- noteNameToPitchClass token = noteName pc
  | Just fifths <- parseNumberedKeySig token = keyPitches fifths
  | otherwise = []

-- |Token parser for the key and roots contexts: a note name is a single
-- pitch class, so @E'@ and @E@ agree here.
parseUnifiedToken :: Text -> [PCInt]
parseUnifiedToken = tokenWith pure

-- |Parse numbered key signature: "1#", "2b", "0#", "11b", etc., as a
-- position on the circle of fifths (flats negative).
parseNumberedKeySig :: Text -> Maybe Int
parseNumberedKeySig t = case T.unsnoc t of
  Just (num, '#') -> count num
  Just (num, 'b') -> negate <$> count num
  _               -> Nothing
  where
    count num = case reads (T.unpack num) :: [(Int, String)] of
      [(n, "")] -> Just n
      _         -> Nothing

-------------------------------------------------------------------------------
-- Parsing: Fundamentals\/Roots
-------------------------------------------------------------------------------

-- |Parse fundamentals (root notes) filter.
--
-- Formats:
--   * Note names: @"E F# G"@ → individual pitches [4,6,7]
--   * Numbered key sig: @"1b"@ = F major roots, @"2#"@ = D major roots
--   * Wildcard: @"*"@
--   * Removal: @"C G -G"@ (C and G minus G), @"* -E -A"@ (all except E,A)
parseFunds :: Text -> [PCInt]
parseFunds = parseWithTokens parseUnifiedToken

-- |Resolve roots with special options "key" and "tones".
-- 
-- This function allows root selection to be derived from other filter values:
--   * @"key"@: Use the same pitch classes as the key filter produces
--   * @"tones"@: Use the key-filtered overtones (effective upper structure)
--   * Other values: Parsed via parseFunds as normal
--
-- The two words are tokens of the roots grammar, so they combine with
-- the others and take subtraction: @"key -G"@ is the key without G.
--
-- Arguments:
--   * overtoneFilter: The overtones\/tuning filter string
--   * keyFilter: The key filter string  
--   * rootsFilter: The roots filter string (may use "key" or "tones")
--
-- Examples:
--   resolveRoots "E A D G" "1#" "key"    -> G major scale degrees [0,2,4,6,7,9,11]
--   resolveRoots "E A D G" "1#" "tones"  -> key-filtered overtones from E A D G
--   resolveRoots "E A D G" "1#" "key -G" -> [0,2,4,6,9,11]
--   resolveRoots "E A D G" "1#" "C G"    -> [0, 7]
resolveRoots :: Text -> Text -> Text -> [PCInt]
resolveRoots overtoneFilter keyFilter = parseWithTokens rootToken
  where
    rootToken t = case lookup t (rootWords overtoneFilter keyFilter) of
      Just pcs -> pcs
      Nothing  -> parseUnifiedToken t

-- |The roots words that stand for sets drawn from the other two filters.
rootWords :: Text -> Text -> [(Text, [PCInt])]
rootWords overtoneFilter keyFilter =
  [ ("key", keyPcs)
  , ("tones", if isWildcard keyFilter then tones else Prelude.filter (`elem` keyPcs) tones) ]
  where
    keyPcs = parseKey keyFilter
    tones  = parseOvertones overtoneFilter

-------------------------------------------------------------------------------
-- Generalized Parsing (combines all notations)
-------------------------------------------------------------------------------

-- |Token parser for the overtones context: a note name is a string,
-- yielding its overtones.
parseGeneralToken :: Text -> [PCInt]
parseGeneralToken = tokenWith overtoneSeries

-------------------------------------------------------------------------------
-- Overtone and Tuning Filters
-------------------------------------------------------------------------------

-- |Parse a tuning: the same grammar as 'parseOvertones'.
parseTuning :: Text -> [PCInt]
parseTuning = parseOvertones

-- |Parse an overtones filter with full notation support: a note name is a
-- string yielding its three overtones (root, P5, M3), a primed name the one
-- pitch, and a @-@ prefix removes: @"C E -E'"@ is the overtones of C and E
-- without the pitch E.
parseOvertones :: Text -> [PCInt]
parseOvertones = parseWithTokens parseGeneralToken

-------------------------------------------------------------------------------
-- String-Friendly Versions (for Tidal live coding)
-- These accept String instead of Text for seamless REPL use
-------------------------------------------------------------------------------

-- |Parse overtones from a String (Tidal-friendly)
-- Example: overtones "E A D G" -> bass tuning overtones
overtones :: String -> [PCInt]
overtones = parseOvertones . T.pack

-- |Parse key from a String (Tidal-friendly)
-- Example: key "1#" -> G major, key "2b" -> Bb major
key :: String -> [PCInt]
key = parseKey . T.pack

-- |Parse fundamentals from a String (Tidal-friendly)
-- Example: funds "E F# G" -> [4, 6, 7]
funds :: String -> [PCInt]
funds = parseFunds . T.pack

-- |Parse tuning from a String (Tidal-friendly)
tuning :: String -> [PCInt]
tuning = parseTuning . T.pack

-- |Check if a string is a wildcard (Tidal-friendly)
wildcard :: String -> Bool
wildcard = isWildcard . T.pack

-------------------------------------------------------------------------------
-- Utilities
-------------------------------------------------------------------------------

-- |Remove duplicates and sort
unique :: [PCInt] -> [PCInt]
unique = sort . nub

-- |Partition input tokens into positive and negative (those prefixed with '-')
-- Returns (positive tokens, negative tokens with '-' prefix stripped)
partitionTokens :: Text -> ([Text], [Text])
partitionTokens input =
  let tokens = T.words $ T.toLower input
      (negTokens, posTokens) = partition (T.isPrefixOf "-") tokens
      negTokens' = map (T.drop 1) negTokens
  in (posTokens, negTokens')

-- |Tokens in a filter string that the given per-token parser does not
-- recognise. The silent-[] convention means a typo ("bahc", "fall7",
-- "rise<1 2" with its bracket unclosed) simply vanishes from the rule
-- set; this names the vanished tokens so the context boundary can warn
-- once per generation. Subtraction prefixes are stripped before checking;
-- when @allowDirections@ (the roots context) the first direction token is
-- excluded, since 'parseBassDirectionSpec' consumes it, and any later one
-- is named, since nothing reads it; the roots words @key@ and @tones@
-- ('resolveRoots') are accepted there too.
unrecognizedTokens :: (Text -> [PCInt]) -> Bool -> Text -> [Text]
unrecognizedTokens tokParse allowDirections input
  | isWildcard input = []
  | otherwise =
      [ tok0
      | (i, tok0) <- zip [0 :: Int ..] toks
      , not (allowDirections && Just i == firstDirection)
      , let tok = T.toLower (maybe tok0 id (T.stripPrefix "-" tok0))
      , not (T.null tok)
      , not (isWildcard tok)
      , not (allowDirections && tok `elem` map fst (rootWords "" ""))
      , null (tokParse tok)
      ]
  where
    toks = splitBracketed (T.strip input)
    firstDirection = lookup True [ (parseDirectionToken t /= Nothing, i) | (i, t) <- zip [0 ..] toks ]

-------------------------------------------------------------------------------
-- Bass Direction
-------------------------------------------------------------------------------

-- |Concrete direction action resolved for a single generation step.
-- When active, the bass\/root at the next step is forced to the Nth note
-- above (Rise) or below (Fall) in the allowed set, with mod-12 wrapping.
-- Step size 1 = closest note, 2 = skip one, etc.
data BassDirection = Rise !Int | Fall !Int
  deriving (Show, Eq)

-- |Whether a parsed direction rises or falls.
data BDKind = RiseK | FallK
  deriving (Show, Eq)

-- |How to pick a step size from 'bdsChoices' at each generation step.
data BDSelector
  = BDFixed       -- ^ single value (bare @rise@, @rise2@, or @rise\<n\>@)
  | BDRotate      -- ^ cycle choices by step index (space-delimited @\<…\>@)
  | BDRandomPick  -- ^ uniform random per step (comma-delimited @\<…\>@)
  deriving (Show, Eq)

-- |Parsed specification for a rise\/fall direction token. Resolved per step
-- at generation time to a concrete 'BassDirection' (or 'Nothing' when the
-- optional @?@ flag causes the direction to be skipped for that step).
data BassDirectionSpec = BassDirectionSpec
  { bdsKind     :: !BDKind
  , bdsChoices  :: ![Int]       -- ^ non-empty, each in @1..6@
  , bdsSelector :: !BDSelector
  , bdsOptional :: !Bool        -- ^ @True@ when the token ended in @?@
  } deriving (Show, Eq)

-- |Split input on whitespace, but keep substrings inside matching
-- angle brackets as a single token. Used by the bass-direction parser
-- so that @rise\<1 2\>@ survives tokenization.
splitBracketed :: Text -> [Text]
splitBracketed = go (0 :: Int) "" [] . T.unpack
  where
    flushTok acc cur = if null cur then acc else T.pack (reverse cur) : acc
    go _ cur acc [] = reverse (flushTok acc cur)
    go 0 cur acc (c:cs)
      -- Whitespace directly before a bracket group binds the group to a
      -- preceding bare direction word: "fall <1,2>" reads as "fall<1,2>".
      -- After any other token the group stands alone, so "C E G <1,2>"
      -- keeps G and names "<1,2>" as the token it does not understand.
      | Char.isSpace c, ('<':_) <- dropWhile Char.isSpace cs
      , map Char.toLower (reverse cur) `elem` ["rise", "fall"] =
          go 0 cur acc (dropWhile Char.isSpace cs)
      | Char.isSpace c = go 0 "" (flushTok acc cur) cs
      | c == '<'       = go 1 (c : cur) acc cs
      | otherwise      = go 0 (c : cur) acc cs
    go d cur acc (c:cs)
      | c == '<' = go (d + 1) (c : cur) acc cs
      | c == '>' = go (d - 1) (c : cur) acc cs
      | otherwise = go d (c : cur) acc cs

-- |Try to parse a single token (already bracket-aware) as a direction spec.
-- Returns 'Nothing' for non-direction tokens and for malformed directions.
parseDirectionToken :: Text -> Maybe BassDirectionSpec
parseDirectionToken tok =
  let low = T.toLower tok
      (core, optional) =
        if T.isSuffixOf "?" low
          then (T.init low, True)
          else (low, False)
      validStep n = n >= 1 && n <= 6
      parseDigit t = case T.unpack t of
        [c] | Char.isDigit c ->
          let n = Char.digitToInt c
          in if validStep n then Just n else Nothing
        _ -> Nothing
      stripKind t
        | Just r <- T.stripPrefix "rise" t = Just (RiseK, r)
        | Just r <- T.stripPrefix "fall" t = Just (FallK, r)
        | otherwise                        = Nothing
  in do
       (kind, rest) <- stripKind core
       (choices, selector) <-
         if T.null rest
           then Just ([1], BDFixed)
           else if T.isPrefixOf "<" rest && T.isSuffixOf ">" rest
             then
               let inner      = T.drop 1 (T.init rest)
                   hasComma   = T.any (== ',') inner
                   pieces     =
                     if hasComma
                       then concatMap T.words (T.splitOn "," inner)
                       else T.words inner
                   parsed     = mapM parseDigit pieces
               in case parsed of
                    Just ns@(_:_) ->
                      Just (ns, if hasComma then BDRandomPick else BDRotate)
                    _ -> Nothing
             else
               case parseDigit rest of
                 Just n  -> Just ([n], BDFixed)
                 Nothing -> Nothing
       pure (BassDirectionSpec kind choices selector optional)

-- |Extract a bass-direction spec from a roots filter string.
-- Returns the first token that parses as a direction; 'Nothing' otherwise.
--
-- Examples:
--   parseBassDirectionSpec "* fall"            -- Just (fixed Fall 1)
--   parseBassDirectionSpec "* rise1"           -- Just (fixed Rise 1) -- alias for "rise"
--   parseBassDirectionSpec "* rise3"           -- Just (fixed Rise 3)
--   parseBassDirectionSpec "* fall2?"          -- Just (fixed Fall 2, optional)
--   parseBassDirectionSpec "* fall\<3 2 1\>"     -- Just (rotate Fall [3,2,1])
--   parseBassDirectionSpec "* rise\<1,2\>"       -- Just (random Rise [1,2])
--   parseBassDirectionSpec "* rise\<1 2,3\>?"    -- Just (random Rise [1,2,3], optional)
--   parseBassDirectionSpec "C E G"             -- Nothing
parseBassDirectionSpec :: Text -> Maybe BassDirectionSpec
parseBassDirectionSpec input =
  case mapMaybe parseDirectionToken (splitBracketed input) of
    (s:_) -> Just s
    []    -> Nothing

-- |Strip the direction token from a roots filter string,
-- leaving only the pitch set specification for normal parsing.
--
-- Examples:
--   stripDirectionToken "* fall"               == "*"
--   stripDirectionToken "0# rise1"              == "0#"
--   stripDirectionToken "0# rise?"              == "0#"
--   stripDirectionToken "C E G fall\<2,3\>"      == "C E G"
--   stripDirectionToken "C E G"                 == "C E G"
stripDirectionToken :: Text -> Text
stripDirectionToken input =
  let tokens    = splitBracketed input
      isDir t   = case parseDirectionToken t of
                    Just _  -> True
                    Nothing -> False
      filtered  = filter (not . isDir) tokens
  in T.unwords filtered

-- |Find the Nth pitch class ABOVE the current one in the allowed set,
-- sorted by ascending circular distance. Step 1 = closest, 2 = skip one, etc.
-- When N exceeds the set size, wraps around using modular indexing.
-- If the set has only the current note, returns it (pedal).
--
-- Examples (with C major = {0,2,4,5,7,9,11}):
--   nthAbove 1 7 cMaj == 9   (G → A, closest)
--   nthAbove 3 0 cMaj == 5   (C → F, 3rd above)
--   nthAbove 1 11 cMaj == 0  (B → C, wraps mod-12)
--   nthAbove 1 0 {0} == 0    (pedal)
nthAbove :: Int -> Int -> IntSet.IntSet -> Int
nthAbove n current allowed =
  let others = IntSet.delete current allowed
  in if IntSet.null others
     then current  -- pedal: single-element set
     else let sorted = sortBy (\a b -> compare ((a - current) `mod` 12) ((b - current) `mod` 12))
                              (IntSet.toList others)
          in sorted !! ((n - 1) `mod` length sorted)

-- |Find the Nth pitch class BELOW the current one in the allowed set,
-- sorted by ascending circular distance downward. Step 1 = closest, etc.
-- When N exceeds the set size, wraps around using modular indexing.
-- If the set has only the current note, returns it (pedal).
--
-- Examples (with C major = {0,2,4,5,7,9,11}):
--   nthBelow 1 7 cMaj == 5   (G → F, closest)
--   nthBelow 3 7 cMaj == 2   (G → D, 3rd below)
--   nthBelow 1 0 cMaj == 11  (C → B, wraps mod-12)
--   nthBelow 1 5 {5} == 5    (pedal)
nthBelow :: Int -> Int -> IntSet.IntSet -> Int
nthBelow n current allowed =
  let others = IntSet.delete current allowed
  in if IntSet.null others
     then current  -- pedal: single-element set
     else let sorted = sortBy (\a b -> compare ((current - a) `mod` 12) ((current - b) `mod` 12))
                              (IntSet.toList others)
          in sorted !! ((n - 1) `mod` length sorted)
