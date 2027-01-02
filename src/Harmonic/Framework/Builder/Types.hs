-- |
-- Module      : Harmonic.Framework.Builder.Types
-- Description : Types for the harmonic generation engine
--
-- Data types and configuration for the Builder module.
-- Includes HarmonicContext, ParsedContext,
-- and all diagnostic types.

module Harmonic.Framework.Builder.Types
  ( -- * Harmonic Context (R constraints)
    HarmonicContext(..)
  , harmonicContext
  , hContext

    -- * Context Modifiers
  , Drift(..)
  , hcOvertones
  , hcKey
  , hcRoots
  , dissonant
  , consonant
  , invSkip
  , hcPedal
  , hcTristrata

    -- * Pre-parsed Context
  , ParsedContext(..)
  , parseContextOnce
  , keySpellingOf

    -- * Bass Direction (re-exported from Filter)
  , BassDirection(..)
  , BassDirectionSpec(..)
  , BDKind(..)
  , BDSelector(..)

    -- * Generation Configuration (Modifier-Based API)
  , Verbosity(..)
  , diagLevelOf
  , GenConfig(..)
  , GenMode(..)
  , TransitionSource

    -- * Diagnostics Types
  , TransformTrace(..)
  , AdvanceTrace(..)
  , StepDiagnostic(..)
  , PolyDiag(..)
  , GenerationDiagnostics(..)
  , AttemptDiagnostic(..)
  ) where

import           Data.List (intercalate)
import qualified Data.IntSet as IntSet
import qualified Data.Text as T
import           Data.Text (Text)

import qualified Harmonic.Rules.Types.Harmony as H
import qualified Harmonic.Evaluation.Database.Query as Q
import qualified Harmonic.Rules.Types.Pitch as P
import qualified Harmonic.Rules.Types.Progression as Prog
import qualified Harmonic.Rules.Types.ProgressionContext as PC
import qualified Harmonic.Rules.Types.Scale as Sc
import qualified Harmonic.Evaluation.Scoring.Progression as PS
import           Harmonic.Rules.Constraints.Filter (parseOvertones, parseKey, isWildcard, resolveRoots, unrecognizedTokens, parseGeneralToken, parseUnifiedToken,
                                                     BassDirection(..), BassDirectionSpec(..),
                                                     BDKind(..), BDSelector(..),
                                                     parseBassDirectionSpec, stripDirectionToken,
                                                     noteNameToPitchClass)

-------------------------------------------------------------------------------
-- Harmonic Context (R Constraints)
-------------------------------------------------------------------------------

-- |Harmonic context defines the Rules (R) that constrain the generative space.
--
-- These filters are applied BEFORE database evaluation (R in R→E→T pipeline),
-- limiting which cadences can even be considered as candidates.
--
-- Three-part filtering system:
--   * overtones: Pitch candidate set (e.g., "E A D G" for bass tuning overtones)
--   * key: Key filter applied to candidates: a numbered signature for a
--     major scale ("0#", "1#", "2b"); a note name is that one pitch
--   * roots: Root\/bass candidate set (e.g., "E F# G", or "1#" for a key's roots)
--
-- Filters use "*" as wildcard (match all). A blank string is not a
-- wildcard: it allows no pitch.
data HarmonicContext = HarmonicContext
  { _hcOvertones        :: Text   -- ^ Filter by overtone content ("*" = all)
  , _hcKey              :: Text   -- ^ Filter by key signature ("0#", "1#", "2b", "*")
  , _hcRoots            :: Text   -- ^ Filter by root notes ("*" = all)
  , _hcDrift            :: Drift  -- ^ Dissonance drift direction
  , _hcInversionSpacing :: Int    -- ^ Minimum non-inversions between inversions (default 0)
  , _hcPedal            :: Text   -- ^ Required\/preferred tones ("C G?", "" = no pedal)
  , _hcTristrata        :: Text   -- ^ Tristrata allow-list ("" = all 12; "5" = only #5; "1 2 5" = whitelist)
  } deriving (Eq)

instance Show HarmonicContext where
  show ctx = intercalate " | " $ filter (not . null)
    [ "overtones " ++ T.unpack (_hcOvertones ctx)
    , "key " ++ T.unpack (_hcKey ctx)
    , "roots " ++ T.unpack (_hcRoots ctx)
    , driftStr (_hcDrift ctx)
    , invStr (_hcInversionSpacing ctx)
    , pedalStr (_hcPedal ctx)
    , tristrataStr (_hcTristrata ctx)
    ]
    where
      driftStr Free      = ""
      driftStr Dissonant = "drift dissonant"
      driftStr Consonant = "drift consonant"
      invStr 0 = ""
      invStr n = "inv skip " ++ show n
      pedalStr t = if T.null (T.strip t) then "" else "pedal " ++ T.unpack t
      tristrataStr t = if T.null (T.strip t) then "" else "tristrata " ++ T.unpack t

-- |Constructor for HarmonicContext.
--
-- Arguments:
--   * overtones: Pitch set filter ("E A D G", "C", "*")
--   * key: Key signature filter ("0#", "1#", "2b", "*")
--   * roots: Root notes filter ("E F# G", "1#", "*")
--
-- Example:
--   harmonicContext "*" "*" "*"        -- No filtering (all candidates)
--   harmonicContext "E A D G" "0#" "*" -- Bass tuning, C major key
--   harmonicContext "*" "1#" "E G"     -- G major key, E\/G roots only
-- String (not Text) so editor plugins that wrap literals in Tidal's
-- @deltaContext@ (which has a Stringy String instance but no Text one)
-- can pass filter strings straight through.
harmonicContext :: String -> String -> String -> HarmonicContext
harmonicContext o k r = HarmonicContext (T.pack o) (T.pack k) (T.pack r) Free 0 "" ""

-- |Default harmonic context for Tidal live coding: all wildcards (chromatic).
-- Named 'hContext' to avoid collision with TidalCycles' EventF.context field.
--
-- Use modifier functions to constrain the context:
--
-- @
-- ctx = invSkip 2
--     $ consonant
--     $ hcRoots "C E G"
--     $ hcKey "0#"
--     $ hcOvertones "E A D G"
--     $ hContext
-- @
hContext :: HarmonicContext
hContext = HarmonicContext "*" "*" "*" Free 0 "" ""

-------------------------------------------------------------------------------
-- Dissonance Drift
-------------------------------------------------------------------------------

-- |Direction of dissonance drift across a generated progression.
--
-- When applied to a HarmonicContext, the generation engine filters the
-- candidate pool at each step so that only chords with equal or greater
-- (Dissonant) or equal or lesser (Consonant) dissonance than the current
-- chord are preferred. Free imposes no constraint (default).
--
-- __Advisory, not hard__: if the drift predicate would empty the pool at a
-- step, the filter relaxes and that step proceeds unconstrained rather than
-- reaching an absorbing state ('Harmonic.Framework.Builder.Core.applyDriftFilter' in Builder.Core). Note the
-- predicate is 'Harmonic.Evaluation.Scoring.Dissonance.dissonanceScore' — an evaluation function acting as a
-- filter, the documented E-inside-R leak (see ARCHITECTURE §2).
data Drift = Dissonant | Consonant | Free deriving (Show, Eq)

-- |Set overtone filter. Default: @"*"@ (all pitches).
--
-- @hcOvertones "E A D G" $ hContext@ — bass tuning overtones
hcOvertones :: String -> HarmonicContext -> HarmonicContext
hcOvertones o ctx = ctx { _hcOvertones = T.pack o }

-- |Set key filter. Default: @"*"@ (chromatic).
--
-- @hcKey "0#" $ hContext@ — C major
hcKey :: String -> HarmonicContext -> HarmonicContext
hcKey k ctx = ctx { _hcKey = T.pack k }

-- |Set roots\/bass filter. Default: @"*"@ (all roots).
--
-- @hcRoots "C E G" $ hContext@ — only C, E, G as bass notes
hcRoots :: String -> HarmonicContext -> HarmonicContext
hcRoots r ctx = ctx { _hcRoots = T.pack r }

-- |Modify context to trend toward increasing dissonance.
-- Each subsequent chord should have dissonance >= the current chord;
-- advisory — relaxes at any step where it would empty the pool.
dissonant :: HarmonicContext -> HarmonicContext
dissonant ctx = ctx { _hcDrift = Dissonant }

-- |Modify context to trend toward decreasing dissonance.
-- Each subsequent chord should have dissonance <= the current chord;
-- advisory — relaxes at any step where it would empty the pool.
consonant :: HarmonicContext -> HarmonicContext
consonant ctx = ctx { _hcDrift = Consonant }

-- |Set minimum number of non-inversion states between inversions.
--
-- @invSkip 0@ allows inversions at any step (default, current behaviour).
-- @invSkip 1@ requires at least 1 non-inversion between inversions.
-- @invSkip 2@ requires at least 2 non-inversions between inversions.
-- The starting state counts toward the counter (a non-inversion start
-- means the first generated step may already be an inversion with @invSkip 1@).
--
-- __Advisory, not hard__: if excluding inversions would empty the pool at a
-- step, the spacing constraint relaxes for that step rather than halting
-- generation.
invSkip :: Int -> HarmonicContext -> HarmonicContext
invSkip n ctx = ctx { _hcInversionSpacing = n }

-- |Require specific pitch classes to be present in every generated chord.
--
-- Tokens are note names (@"C"@, @"G#"@, @"Bb"@). A trailing @?@ marks a tone
-- as preferred rather than required — it is applied when it does not reduce
-- the candidate pool below a minimum viable size, and relaxed otherwise.
--
-- __Advisory at the limit__: the relaxation chain is preferred → required →
-- unfiltered (@applyPedalFilter@ in Builder.Core), so even /required/ tones
-- are dropped as a last resort at a step where enforcing them would leave no
-- candidates — generation never reaches an absorbing state through a pedal
-- constraint.
--
-- @hcPedal "C" $ hContext@       — C must appear in every chord
-- @hcPedal "C G" $ hContext@     — C and G must both appear
-- @hcPedal "C G?" $ hContext@    — C required, G preferred
hcPedal :: String -> HarmonicContext -> HarmonicContext
hcPedal p ctx = ctx { _hcPedal = T.pack p }

-- |Restrict the active tristrata pool for 'Harmonic.Framework.Builder.genP'.
--
-- @""@ (default) — all 12 tristrata allowed.
-- @"5"@          — lock to a single tristrata (here #5, IV-VI-X).
-- @"1 2 5"@      — whitelist multiple tristrata.
-- @"[1,2,5]"@    — bracket form accepted.
--
-- Parsed via 'Sc.parseTristrataList'; a token that is not an index 1..12 is
-- named in a warning and takes no part in the lock.
hcTristrata :: String -> HarmonicContext -> HarmonicContext
hcTristrata t ctx = ctx { _hcTristrata = T.pack t }

-------------------------------------------------------------------------------
-- Pre-parsed Context
-------------------------------------------------------------------------------

-- |Pre-parsed HarmonicContext for O(1) membership tests.
-- Computed once per generation run, avoiding repeated text parsing.
data ParsedContext = ParsedContext
  { pcEffectiveOvertones :: !IntSet.IntSet  -- ^ Key-filtered overtone pitch classes
  , pcAllowedBassNotes   :: !IntSet.IntSet  -- ^ Resolved root\/bass pitch classes
  , pcIsRootsWild        :: !Bool           -- ^ Whether roots filter is wildcard
  , pcIsKeyWild          :: !Bool           -- ^ Whether key filter is wildcard
  , pcIsOvertonesWild    :: !Bool           -- ^ Whether overtones filter is wildcard
  , pcRawOvertones       :: ![Int]          -- ^ Raw overtone list (for fallback triad generation)
  , pcBassDirectionSpec  :: !(Maybe BassDirectionSpec)  -- ^ Rise\/fall bass direction spec (resolved per step)
  , pcDrift              :: !Drift                  -- ^ Dissonance drift direction
  , pcInversionSpacing   :: !Int                    -- ^ Minimum non-inversions between inversions
  , pcPedalRequired      :: !IntSet.IntSet  -- ^ Pitch classes that must be present in every chord
  , pcPedalPreferred     :: !IntSet.IntSet  -- ^ Preferred pitch classes (relaxed if pool too small)
  , pcAllowedTristrata   :: ![Sc.Tristrata] -- ^ Tristrata allow-list ('Harmonic.Framework.Builder.genP' only; default = all 12)
  , pcMovementFrame      :: !H.MovementFrame -- ^ What the candidates' movements measure. Default 'H.RootMotion', the classical graph's frame; the jazz walk sets 'H.BassMotion'.
  , pcStrictContainment  :: !Bool           -- ^ When 'True', every absolute PC of a candidate cadence (including the bass) must be a member of 'pcEffectiveOvertones'. Default 'False': 'Harmonic.Framework.Builder.gen' lets the bass stand outside the overtone set. @runStrataGen@ sets 'True' per bar to enforce single-strata containment.
  , pcKeySpelling        :: !(Maybe H.EnharmonicSpelling) -- ^ Enharmonic side implied by the declared key signature ('Nothing' for wildcard \/ 0-accidental \/ C). When present it overrides per-bar spelling inference — a five-flat context never prints F#.
  , pcWarnings           :: ![String]       -- ^ What the filter strings could not mean: tokens no parser recognised (the silent-[] convention would otherwise drop them without a trace), blank filters, and filters that leave no chord to build. Printed once per generation by the Builder facade.
  }

-- |Parse pedal tone string into required and preferred IntSets.
-- Tokens ending in @?@ are preferred; all others are required. A token
-- that is not a note name takes no part ('pedalRejects' names it).
parsePedalTones :: Text -> (IntSet.IntSet, IntSet.IntSet)
parsePedalTones input =
  let pairs = map pedalToken (T.words input)
      required  = IntSet.fromList [pc | (True,  Just pc) <- pairs]
      preferred = IntSet.fromList [pc | (False, Just pc) <- pairs]
  in (required, preferred)

-- |A pedal token as (required?, its pitch class if it is a note name).
pedalToken :: Text -> (Bool, Maybe Int)
pedalToken t
  | T.isSuffixOf "?" t = (False, noteNameToPitchClass (T.init t))
  | otherwise          = (True,  noteNameToPitchClass t)

-- |Pedal tokens that are not a note name.
pedalRejects :: Text -> [Text]
pedalRejects input = [ t | t <- T.words input, snd (pedalToken t) == Nothing ]

-- |Parse a HarmonicContext once into efficient lookup structures.
parseContextOnce :: HarmonicContext -> ParsedContext
parseContextOnce ctx =
  let rawOvertones = parseOvertones (_hcOvertones ctx)
      keyPcs = parseKey (_hcKey ctx)
      keyWild = isWildcard (_hcKey ctx)
      effectiveOvertones = if keyWild
                           then rawOvertones
                           else filter (`elem` keyPcs) rawOvertones
      -- Strip direction token before resolving roots
      rootsRaw = _hcRoots ctx
      rootsStripped = stripDirectionToken rootsRaw
      bassDirSpec = parseBassDirectionSpec rootsRaw
      allowedBassNotes = resolveRoots (_hcOvertones ctx) (_hcKey ctx) rootsStripped
      (pedalReq, pedalPref) = parsePedalTones (_hcPedal ctx)
      allowedTS =
        let idxs = Sc.parseTristrataList (T.unpack (_hcTristrata ctx))
        in if null idxs
             then Sc.validTristrata
             else map Sc.tristrataIndex idxs
      -- Unrecognised filter tokens, per context. The parsers keep their
      -- silent-[] convention (a live set must not crash on a typo); this
      -- names what vanished so the Builder can warn once per generation.
      rootsMagic = T.toLower (T.strip rootsStripped) `elem` ["key", "tones"]
      warnFor label raw toks =
        [ "⚠ " ++ label ++ ": unrecognised token '" ++ T.unpack t
          ++ "' in \"" ++ T.unpack raw ++ "\" (ignored)"
        | t <- toks ]
      -- A blank filter is not a wildcard: it allows no pitch at all.
      blank label raw =
        [ "⚠ " ++ label ++ ": a blank filter allows no pitch at all — write \"*\" for no constraint"
        | T.null (T.strip raw) ]
      effective = IntSet.fromList effectiveOvertones
      basses    = IntSet.fromList allowedBassNotes
      rootsWild = isWildcard rootsStripped
      anyBlank  = any (T.null . T.strip) [_hcOvertones ctx, _hcKey ctx, rootsStripped]
      -- A rise or fall target is let in from outside the tone set, so
      -- with a direction a chord needs only two tones from it.
      needed    = maybe 3 (const 2) bassDirSpec
      -- Filters that read cleanly and still leave no chord to build.
      noChord
        | anyBlank = []
        | IntSet.size effective < needed =
            [ "⚠ context: overtones and key together leave " ++ show (IntSet.size effective)
              ++ " pitch class(es) — no chord fits" ]
        | not rootsWild && bassDirSpec == Nothing
            && IntSet.null (IntSet.intersection basses effective) =
            [ "⚠ roots: none of the roots is among the tones the overtones and key allow — no chord fits" ]
        | otherwise = []
      -- A required pedal tone outside the tones a chord may use can sound
      -- in no chord; the walk then gives it up at every step. Under a rise
      -- or fall the bass may leave the tone set for an allowed root, so
      -- those count as reachable.
      reachable = case bassDirSpec of
        Nothing -> effective
        Just _  -> effective `IntSet.union` basses
      strayPedal =
        [ "⚠ pedal: " ++ unwords [ T.unpack t | t <- T.words (_hcPedal ctx)
                                 , (True, Just pc) <- [pedalToken t]
                                 , not (IntSet.member pc reachable) ]
          ++ " lies outside the tones the overtones and key allow — no chord can hold it"
        | not anyBlank
        , not (IntSet.null (pedalReq `IntSet.difference` reachable)) ]
      -- A triad has three tones: a fourth required tone is given up at
      -- every step of every walk but the jazz one, whose chords run larger.
      crowdedPedal =
        [ "⚠ pedal: " ++ show (IntSet.size pedalReq) ++ " required tones — a triad holds three, so only genJ's larger chords can hold them all (mark the others preferred with ?)"
        | IntSet.size pedalReq > 3 ]
      warnings =
           warnFor "overtones" (_hcOvertones ctx)
             (unrecognizedTokens parseGeneralToken False (_hcOvertones ctx))
        ++ warnFor "key" (_hcKey ctx)
             (unrecognizedTokens parseUnifiedToken False (_hcKey ctx))
        ++ (if rootsMagic then []
            else warnFor "roots" rootsRaw
                   (unrecognizedTokens parseUnifiedToken True rootsRaw))
        ++ warnFor "pedal" (_hcPedal ctx) (pedalRejects (_hcPedal ctx))
        ++ warnFor "tristrata" (_hcTristrata ctx)
             (map T.pack (Sc.tristrataRejects (T.unpack (_hcTristrata ctx))))
        ++ blank "overtones" (_hcOvertones ctx)
        ++ blank "key" (_hcKey ctx)
        ++ [ "⚠ roots: \"" ++ T.unpack rootsRaw ++ "\" names no roots — write \"*\" before the direction for any root"
           | T.null (T.strip rootsStripped) ]
        ++ noChord
        ++ strayPedal
        ++ crowdedPedal
  in ParsedContext
    { pcEffectiveOvertones = IntSet.fromList effectiveOvertones
    , pcAllowedBassNotes   = IntSet.fromList allowedBassNotes
    , pcIsRootsWild        = isWildcard rootsStripped
    , pcIsKeyWild          = keyWild
    , pcIsOvertonesWild    = isWildcard (_hcOvertones ctx)
    , pcRawOvertones       = rawOvertones
    , pcBassDirectionSpec  = bassDirSpec
    , pcDrift              = _hcDrift ctx
    , pcInversionSpacing   = _hcInversionSpacing ctx
    , pcPedalRequired      = pedalReq
    , pcPedalPreferred     = pedalPref
    , pcAllowedTristrata   = allowedTS
    , pcMovementFrame      = H.RootMotion
    , pcStrictContainment  = False
    , pcKeySpelling        = keySpellingOf (_hcKey ctx)
    , pcWarnings           = warnings
    }

-- |Enharmonic side implied by a key-signature string. A key filter may
-- carry several tokens (their pitch sets union into the candidate pool),
-- so the side is a per-token vote: every token flat-side -> flat, every
-- token sharp-side -> sharp, mixed or indeterminate -> neutral (spelling
-- falls back to content inference and continuity). Count forms carry
-- their side directly ("2b" flat, "3#" sharp; zero-accidental forms are
-- neutral); note-name forms follow the circle of fifths (F and every
-- flat name -> flat; G, D, A, E, B and every sharp name -> sharp; C is
-- ambiguous -> neutral). Removal tokens ("-G") shape the pool, not the
-- spelling, and do not vote. Wildcards are neutral.
keySpellingOf :: Text -> Maybe H.EnharmonicSpelling
keySpellingOf raw
  | isWildcard raw = Nothing
  | otherwise =
      let toks  = [ t | t <- T.words (T.toLower (T.strip raw))
                      , not ("-" `T.isPrefixOf` t) ]
          sides = [ s | Just s <- map tokenSide toks ]
      in case sides of
           [] -> Nothing
           ss | all (== H.FlatSpelling)  ss -> Just H.FlatSpelling
              | all (== H.SharpSpelling) ss -> Just H.SharpSpelling
              | otherwise                   -> Nothing
  where
    tokenSide t
      | t `elem` ["0#", "0b"]          = Nothing
      | "#" `T.isSuffixOf` t           = Just H.SharpSpelling
      | t == "b"                       = Just H.SharpSpelling  -- the key of B
      | T.any (== 'b') t               = Just H.FlatSpelling
      | t == "f"                       = Just H.FlatSpelling
      | t `elem` ["g", "d", "a", "e"]  = Just H.SharpSpelling
      | otherwise                      = Nothing  -- "c", unrecognised

-------------------------------------------------------------------------------
-- Generation Configuration (Modifier-Based API)
-------------------------------------------------------------------------------

-- |Verbosity level for generation output.
data Verbosity = Silent | Standard | Verbose deriving (Show, Eq)

-- |Per-step diagnostic collection level for a 'Verbosity': Silent
-- collects nothing (nothing would render it), Standard the step trace,
-- Verbose the full transform\/advance traces.
diagLevelOf :: Verbosity -> Maybe Int
diagLevelOf Silent   = Nothing
diagLevelOf Standard = Just 1
diagLevelOf Verbose  = Just 2

-- |Generation mode.
data GenMode
  = Fresh                                      -- ^ Standard gen (new progression)
  | FromProg Prog.Progression !Int !Int        -- ^ Regenerate range in existing triad layer
  | FromProgPC PC.ProgressionContext !Int !Int -- ^ Regenerate range in a strata-aware context (preserves all three layers + provenance)
  | GridMode                                    -- ^ Static repetition of cue chord
  | StrataMode Sc.StrataLabel                  -- ^ 'Harmonic.Framework.Builder.genP' (strata-first, produces ProgressionContext)
  | JazzMode                                    -- ^ 'Harmonic.Framework.Builder.genJ' (walk over the jazz Change graph)
  | FromProgJ PC.ProgressionContext !Int !Int   -- ^ Regenerate range in a jazz-family context
  | PolyMode                                    -- ^ 'Harmonic.Framework.Builder.genE' (polytonal: foundation walk + two partner triad chains)
  | FromProgPoly PC.ProgressionContext !Int !Int -- ^ Regenerate range in a polytonal context (foundation + partner chains, seam-aware)

-- |Configuration for the modifier-based generation API.
--
-- Built via modifier chains:
--
-- @
-- s <- seek "*" $ cue start $ tonal ctx $ len 4 $ entropy 0.3 $ gen
-- @
data GenConfig = GenConfig
  { _gcCue         :: IO H.CadenceState  -- ^ Starting state (default: random; uncued runs resolve it context-aware per family at run time)
  , _gcCueExplicit :: Bool                -- ^ True once @cue@ has been applied. Generators that need a cue from a restricted pool (genP's stratum) draw their own when this is False, and leave a deliberate cue alone when it is True
  , _gcLen         :: Int                 -- ^ Number of chords (default: 4)
  , _gcSeek        :: String              -- ^ Composer blend string (default: "*")
  , _gcEntropy     :: Double              -- ^ Entropy >= 0; targets rank ~e*10 in the pool (default: 0.2)
  , _gcTonal       :: HarmonicContext     -- ^ R constraints (default: hContext)
  , _gcVerbosity   :: Verbosity           -- ^ Output level (default: Silent)
  , _gcMode        :: GenMode             -- ^ Generation mode (default: Fresh)
  , _gcLenOverride :: Maybe Int           -- ^ Set by relStrata \/ absStrata; shadows _gcLen unless len called later
  , _gcRelStrata   :: Maybe [Int]         -- ^ Per-bar position (1..3) in active tristrata
  , _gcAbsStrata   :: Maybe [Sc.StrataLabel] -- ^ Per-bar absolute strata label
  , _gcBoostSame   :: Double              -- ^ the strata walk's lean toward staying on a strata (default 0.90; below 1 leans toward)
  , _gcBoostFlip   :: Double              -- ^ its lean toward returning to the strata of two bars before (default 0.80)
  , _gcBoostTri    :: Double              -- ^ its lean toward keeping the tristrata (default 0.70)
  , _gcSteer       :: Double              -- ^ genJ classical-steer boost strength (default 3.0 — initial calibration; a fully-matched candidate is lifted ~(1+strength)x, several ranks up a Zipf-shaped pool)
  , _gcMaxAttempts   :: Int               -- ^ Maximum generation attempts in rank-and-select (default 1: single-pass behaviour)
  , _gcViableTarget  :: Int               -- ^ Stop early once this many viable attempts have been collected (default 1)
  , _gcViabilityFloor :: Double           -- ^ Minimum 'Harmonic.Evaluation.Scoring.Progression.totalScore' for an attempt to count as viable (default 0.5). Setting 0 recovers structural-only viability.
  , _gcNotes       :: [String]            -- ^ What a modifier could not read in its argument, printed once with the result (default: none)
  , _gcSource      :: Maybe TransitionSource -- ^ The graph source a multi-attempt run opens once and hands to every attempt's walk and to the scorer, so a node is asked for once ('Nothing': each walk opens its own)
  , _gcSeekSplit   :: Maybe Q.SeekSplit   -- ^ The seek string resolved against both graphs. A multi-attempt jazz run resolves it once and hands it to every attempt (default: unresolved)
  }

-- |How a walk key resolves to scored transitions: THE seam between the
-- step engine and any particular graph (or none). Sources return
-- positive scores sorted highest first — exactly the contract
-- @stepChainBody@ documents for its @transitions@ argument.
type TransitionSource = T.Text -> IO [(H.Cadence, Double)]

-------------------------------------------------------------------------------
-- Diagnostics Types
-------------------------------------------------------------------------------

-- |Transform trace captures intermediate values in fromCadenceState → toTriad pipeline.
-- Used for maximum verbosity debugging (gen''). Includes raw DB data plus all transformation stages.
data TransformTrace = TransformTrace
  { ttRawDbIntervals    :: String    -- ^ Raw zero-form intervals from DB: "[P 0,P 4,P 7]"
  , ttRawDbMovement     :: String    -- ^ Raw movement from DB: "desc 3"
  , ttRawDbFunctionality:: String    -- ^ Raw stored functionality from DB: "maj"
  , ttRootPC            :: Int       -- ^ Root pitch class (0-11)
  , ttRootNoteName      :: String    -- ^ Root note name before transform
  , ttTones             :: [Int]     -- ^ Raw cadence intervals (as Ints) before transposition
  , ttTransposedPitches :: [Int]     -- ^ Pitches after adding rootPC to tones (STEP 2)
  , ttNormalizedPs      :: [Int]     -- ^ Result of normalizeWithFund (STEP 3)
  , ttZeroForm          :: [Int]     -- ^ Result of zeroFormPC (STEP 4)
  , ttDetectedRoot      :: String    -- ^ Root from detectInversion
  , ttFunctionality     :: String    -- ^ Result of nameFuncTriad
  , ttFinalChord        :: String    -- ^ Final rendered chord (root + functionality)
  , ttStoredFunc        :: String    -- ^ Original functionality stored in cadence
  } deriving (Show, Eq)

-- |Advance trace captures intermediate values in root advancement.
-- Used for maximum verbosity debugging (gen'').
data AdvanceTrace = AdvanceTrace
  { atCurrentRoot       :: String    -- ^ Note name of the root the movement leaves (the harmonic root in the root frame, the bass in the bass frame)
  , atCurrentRootPC     :: Int       -- ^ Its pitch class
  , atMovement          :: String    -- ^ Movement string (e.g., "asc 3")
  , atMovementInterval  :: Int       -- ^ The movement as semitones upward (mod 12)
  , atNewRootPC         :: Int       -- ^ The root the movement arrives on (mod 12)
  , atNewBassPC         :: Int       -- ^ The bass the new chord sits on: its root, or below it by the inversion offset
  , atNewBass           :: String    -- ^ That bass's note name
  , atEnharmFunc        :: String    -- ^ "flat" or "sharp"
  , atNewRoot           :: String    -- ^ Note name of the root the movement arrives on
  } deriving (Show, Eq)

-- |Diagnostic information for a single generation step
data StepDiagnostic = StepDiagnostic
  { sdStepNumber      :: Int              -- ^ Step number (1-indexed)
  -- PRIOR STATE (before selection)
  , sdPriorCadence    :: String           -- ^ Prior cadence show representation
  , sdPriorRoot       :: String           -- ^ Prior root note
  , sdPriorRootPC     :: Int              -- ^ Prior root PC (0-11)
  , sdPriorFrameRootPC :: Int             -- ^ The pitch class the step's movements leave from: the prior bar's harmonic root in the root frame, its bass in the bass frame
  -- SELECTED FROM DB
  , sdSelectedDbIntervals :: String       -- ^ Selected cadence intervals from DB (zero-form)
  , sdSelectedDbMovement  :: String       -- ^ Selected movement from DB
  , sdSelectedDbFunctionality :: String   -- ^ Selected functionality from DB
  -- CANDIDATE POOL INFO
  , sdGraphCount      :: Int              -- ^ Number of graph candidates found
  , sdGraphTop6       :: [(String, Double)] -- ^ Top 6 graph candidates with confidence
  , sdFallbackCount   :: Int              -- ^ Number of fallback candidates used
  , sdFallbackTop6    :: [(String, Double, Double, Double, Double)] -- ^ Top 6 fallback candidates (name, score, chordDiss, motionDiss, gammaDraw)
  , sdPoolSize        :: Int              -- ^ Total pool size
  , sdEntropyUsed     :: Double           -- ^ Entropy value used
  , sdGammaIndex      :: Int              -- ^ Index selected by gamma sampling
  , sdSelectedFrom    :: String           -- ^ "graph" or "fallback"
  -- POSTERIOR STATE (after advance)
  , sdPosteriorRoot   :: String           -- ^ Posterior root note after advancement
  , sdPosteriorRootPC :: Int              -- ^ Posterior root PC (0-11)
  -- Verbosity 1+ fields (Nothing at verbosity 0)
  , sdRenderedChord   :: Maybe String     -- ^ Actual chord after fromCadenceState (verbosity 1+)
  -- Verbosity 2 fields (Nothing at verbosity 0 or 1)
  , sdTransformTrace  :: Maybe TransformTrace  -- ^ Full transform trace (verbosity 2)
  , sdAdvanceTrace    :: Maybe AdvanceTrace    -- ^ Full advance trace (verbosity 2)
  -- 'Harmonic.Framework.Builder.genP' fields — populated post-step by @runStrataGen@ via 'Strata.hs'.
  -- 'Nothing' for every non-StrataMode run (legacy 'Harmonic.Framework.Builder.gen' paths and
  -- diagnostic callers that don't know about strata).
  , sdTristrataIdx    :: Maybe Int               -- ^ 1-based index into 'Sc.validTristrata'
  , sdTristrata       :: Maybe Sc.Tristrata      -- ^ Active tristrata for this bar
  , sdStrataLabel     :: Maybe Sc.StrataLabel    -- ^ Selected strata for this bar
  , sdMode            :: Maybe Sc.Mode           -- ^ Pair-union mode (strata_prev ∪ strata_curr). 'Nothing' when the bar's 'sdModeResult' is 'Harmonic.Rules.Types.Scale.ModeInvalid' (an overlap that doesn't classify as a 7-PC mode).
  , sdStrataChroma    :: Maybe [P.PitchClass]    -- ^ 5-PC strata chroma
  , sdModeChroma      :: Maybe [P.PitchClass]    -- ^ Mode\/overlap chroma — 7 PCs for 'Harmonic.Rules.Types.Scale.ModeOk', the overlap as it stands for 'Harmonic.Rules.Types.Scale.ModeInvalid'.
  , sdHarmonicRootPC  :: Maybe Int               -- ^ Triad's harmonic root PC (post-detectInversion). 'sdPosteriorRootPC' is the cadence's stored root, which for inversions is the bass — for the strata pivot we want this field instead.
  , sdParentKey       :: Maybe (P.PitchClass, Sc.ScaleFamily) -- ^ Parent key (root, family) of 'sdMode'
  , sdModeResult      :: Maybe Sc.ModeResult     -- ^ Raw mode classification result; 'Harmonic.Rules.Types.Scale.ModeInvalid' surfaces overlap PCs to the renderer
  , sdBarSpelling     :: Maybe H.EnharmonicSpelling -- ^ Single enharmonic spelling for the bar, derived via 'H.inferSpelling' on the mode chroma (triad-root-first). Reused across chord name, strata chroma, mode label, mode chroma, and parent-key tag so the block renders in one coherent accidental system.
  , sdPoly            :: Maybe PolyDiag          -- ^ genE (polytonal) only: partner-layer selection for this bar ('Nothing' everywhere else)
  } deriving (Show, Eq)

-- |Diagnostic record for one polytonal partner draw (the joint (S, M)
-- selection made over a foundation bar). Names are pre-rendered with the
-- bar's own spelling so the renderers stay presentation-only.
data PolyDiag = PolyDiag
  { pdGeometry :: String     -- ^ "common-dyad" (partners share one dyad) or "base-anchored" (different foundation dyads)
  , pdTier     :: String     -- ^ Pool tier the pair came from: "list", "list+enum", "enum", or "free" (unconstrained floor)
  , pdPoolK    :: Int        -- ^ Jointly valid pair count at that tier
  , pdSRank    :: Maybe Int  -- ^ S partner's rank in its own transition list ('Nothing' = enumerated)
  , pdMRank    :: Maybe Int  -- ^ M partner's rank in its own transition list
  , pdSName    :: String     -- ^ Rendered S partner chord
  , pdMName    :: String     -- ^ Rendered M partner chord
  , pdDyad     :: String     -- ^ Rendered pivot tones (the PCs common to all three layers)
  , pdPairTS   :: String     -- ^ Rendered T∪S structure
  , pdPairTM   :: String     -- ^ Rendered T∪M structure
  , pdPairSM   :: String     -- ^ Rendered S∪M structure
  , pdPentad   :: String     -- ^ Rendered T∪S∪M structure
  } deriving (Show, Eq)

-- |Complete diagnostics for a generation run
data GenerationDiagnostics = GenerationDiagnostics
  { gdStartCadence    :: String           -- ^ Starting cadence
  , gdStartRoot       :: String           -- ^ Starting root note
  , gdRequestedLen    :: Int              -- ^ Requested progression length
  , gdActualLen       :: Int              -- ^ Actual progression length
  , gdEntropy         :: Double           -- ^ Entropy parameter used
  , gdSteps           :: [StepDiagnostic] -- ^ Per-step diagnostics
  , gdProgression     :: Prog.Progression -- ^ The generated progression
  , gdNotes           :: [String]         -- ^ What a run has to say about itself (a strata pattern it could not follow, a seek name that sits in both corpora). Carried here so a multi-attempt run prints the winner's once.
  , gdJazzTrace       :: [String]         -- ^ genJ renders its walk trace during generation; emit-once requires the winner's lines to travel with its diagnostics ('[]' for every other family)
  } deriving (Show)

-- |Per-attempt diagnostic record for the multi-attempt rank-and-select
-- (@generateBest@) loop. Captured once per attempt and surfaced at
-- 'Verbose' via 'Harmonic.Framework.Builder.Diagnostics.printAttemptScoreboard'. At 'Silent' \/ 'Standard' the
-- list is discarded after the winner is picked.
data AttemptDiagnostic = AttemptDiagnostic
  { adIndex  :: !Int                   -- ^ 1-based generation order
  , adScore  :: !PS.ProgressionScore   -- ^ Per-axis breakdown (rm\/vl\/cf\/mv)
  , adTotal  :: !Double                -- ^ Weighted total ('PS.totalScore')
  , adViable :: !Bool                  -- ^ Passed viability check ('psModeValidity >= 1 && tot >= floor')
  , adPicked :: !Bool                  -- ^ True iff the winner (fewest direction violations, then highest total)
  , adDirViolations :: !Int            -- ^ Bars moving against an active rise\/fall spec (0 when no spec)
  , adChords :: ![String]              -- ^ Chord-name sequence for the diff column in the scoreboard
  , adPoly   :: !(Maybe PS.PolyScore)  -- ^ Polytonal breakdown (genE only): per-layer scores and divergence
  } deriving (Show, Eq)
