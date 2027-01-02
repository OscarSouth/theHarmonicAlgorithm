-- |
-- Module      : Harmonic.Evaluation.Database.Query
-- Description : Read-only interface to Neo4j for cadence graph traversal
--
-- This module implements the Evaluation (E) component of the Creative Systems
-- Framework. It fetches transition probabilities from Neo4j and resolves
-- composer-weighted scores for candidate cadences.
--
-- The database is treated as abstract\/pitch-agnostic. Root notes and voicings
-- are computed at runtime from user-defined starting conditions.

module Harmonic.Evaluation.Database.Query
  ( -- * Composer Weight Parsing
    ComposerWeights
  , parseComposerWeights
  , parseComposerTokens
  , isOfflineSeek
  , normalizeWeights
  , parseWeightsJson
  
    -- * Graph Queries
  , fetchTransitions
  , fetchTransitionsAggregate

    -- * Jazz (Change) Graph Queries
  , ChangeCandidate(..)
  , parseCandidate
  , fetchChangeTransitions
  , fetchChangeAggregate
  , fetchChangeStarts
  , resolveChangeCue
  , fetchJazzComposers
  , splitSeekByCorpus
  , resolveSeekSplit
  , unmatchedNotes
  , SeekSplit(..)
  , bothCorporaNotes

    -- * Weight Resolution
  , resolveWeights
  , applyComposerBlend
  ) where

import qualified Data.Aeson as A
import qualified Data.Map.Strict as Map
import           Data.Map.Strict (Map)
import qualified Data.Text as T
import           Data.Text (Text)
import qualified Data.Text.Encoding as TE
import           Control.Monad (filterM)
import           Data.Maybe (fromMaybe, isJust, mapMaybe)
import           Data.Either (partitionEithers)
import           Data.List (sortBy)
import           Data.Ord (Down(..))
import           Data.Function (on)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BL
import           Data.Scientific (toRealFloat)

import qualified Data.Set as Set
import           Harmonic.Database (DbActionT, runQuery, runQueryP)
import           Text.Read (readMaybe)
import qualified Harmonic.Rules.Types.Harmony as H
import qualified Harmonic.Rules.Import.Jazz as J

-- | Map from composer name to weight (e.g., "bach" -> 0.7)
type ComposerWeights = Map Text Double

-------------------------------------------------------------------------------
-- Composer Weight Parsing
-------------------------------------------------------------------------------

-- |Parse a composer selection string into normalized weights.
--
-- Composer names are matched case-insensitively against the corpus —
-- @"Bach"@, @"bach"@, @"BACH"@, @"bAcH"@ all collapse to the same key.
-- Names are lower-cased here at parse time; 'resolveWeights' lowercases
-- corpus edge keys at lookup time so the match is robust regardless of
-- the case convention used during corpus ingestion.
--
-- Supported formats:
--   "bach debussy"           -> equal weights, normalized to sum 1.0
--   "Bach:30 Debussy:70"     -> weighted, normalized; case-insensitive
--   "bach:0.3, debussy:0.7"  -> already normalized (or re-normalized if needed)
--
-- Examples:
--   parseComposerWeights "bach debussy"
--     == Map.fromList [("bach", 0.5), ("debussy", 0.5)]
--   parseComposerWeights "Bach:30 DEBUSSY:70"
--     == Map.fromList [("bach", 0.3), ("debussy", 0.7)]
parseComposerWeights :: Text -> ComposerWeights
parseComposerWeights input
  | T.strip input == "*" = Map.empty  -- wildcard: empty → aggregate path
  | otherwise = normalizeWeights (Map.fromListWith (+) (fst (parseComposerTokens input)))

-- |The tokens of a composer selection string in the order written, as
-- (lower-cased name, weight as typed), and a note for each token left out.
-- Every reader of a seek string goes through here, so the blend, the
-- header and the mode line cannot read the same string differently.
--
-- A weight is any positive number (@30@, @0.3@, @.3@, @30%@). A token
-- whose weight is not a number, or is not positive, has no share to give
-- and is left out with a note, never read as 1.
parseComposerTokens :: Text -> ([(Text, Double)], [String])
parseComposerTokens input = partitionEithers' (map parseToken tokens)
  where
    -- A weight belongs to the name before its colon however the two are
    -- spaced, so "bach: 30, debussy: 70" reads as it is meant.
    closed = T.intercalate ":" (map T.strip (T.splitOn ":" input))
    tokens = filter (not . T.null) (T.split (\c -> c == ' ' || c == ',') closed)
    partitionEithers' es = ([ ok | Right ok <- es ], [ note | Left note <- es ])

    parseToken :: Text -> Either String (Text, Double)
    parseToken tok = case T.splitOn ":" tok of
      [name] -> named name 1.0
      [name, wStr] -> case parseWeight wStr of
        Just w | w > 0 -> named name w
        Just _         -> leftOut "a weight must be above zero"
        Nothing        -> leftOut "its weight is not a number"
      _ -> leftOut "write a name, or name:weight"
      where
        leftOut why = Left ("seek: \"" ++ T.unpack tok ++ "\" left out — " ++ why)
        -- A number standing alone is a weight that lost its composer, never
        -- a composer: read as a name it would match nothing and empty the walk.
        named name w
          | T.null name                = leftOut "write a name, or name:weight"
          | isJust (parseWeight name)  = leftOut "a number with no composer name"
          | otherwise                  = Right (T.toLower name, w)

    -- "30", "0.3", ".3" and "30%" (thirty hundredths); only a finite number
    -- is a weight.
    parseWeight :: Text -> Maybe Double
    parseWeight wStr =
      let (digits, scale) = case T.stripSuffix "%" wStr of
            Just d  -> (d, 0.01)
            Nothing -> (wStr, 1)
          padded = if "." `T.isPrefixOf` digits then "0" <> digits else digits
      in case readMaybe (T.unpack padded) :: Maybe Double of
           Just w | not (isNaN w || isInfinite w) -> Just (w * scale)
           _                                      -> Nothing

-- |A seek string that asks for no graph at all.
isOfflineSeek :: Text -> Bool
isOfflineSeek s = T.toLower (T.strip s) == "none"

-- |Normalize weights so they sum to 1.0
normalizeWeights :: ComposerWeights -> ComposerWeights
normalizeWeights weights
  | total <= 0 = weights
  | otherwise  = Map.map (/ total) weights
  where
    total = sum (Map.elems weights)

-------------------------------------------------------------------------------
-- Graph Queries
-------------------------------------------------------------------------------

-- |Fetch all outgoing transitions from a cadence node.
-- 
-- Returns: List of (Cadence, ComposerWeights) pairs for all [:NEXT] edges.
-- The Cadence is reconstructed from Neo4j node properties (movement, chord).
--
-- Query: MATCH (c:Cadence {show: $show})-[r:NEXT]->(n:Cadence) 
--        RETURN n.movement, n.chord, r.weights
fetchTransitions :: Text -> DbActionT [(H.Cadence, ComposerWeights)]
fetchTransitions cadenceShow = do
  let query = T.unlines
        [ "MATCH (c:Cadence {show: $show})-[r:NEXT]->(n:Cadence)"
        , "RETURN n.movement AS movement, n.chord AS chord, r.weights AS weights"
        ]
      params = Map.fromList [("show", A.String cadenceShow)]

  records <- runQueryP query params
  pure $ mapMaybe parseRecord records
  where
    parseRecord :: Map Text A.Value -> Maybe (H.Cadence, ComposerWeights)
    parseRecord record = do
      mvmtVal <- Map.lookup "movement" record
      chordVal <- Map.lookup "chord" record
      weightsVal <- Map.lookup "weights" record
      
      mvmtStr <- extractText mvmtVal
      chordStr <- extractText chordVal
      weightsStr <- extractText weightsVal
      
      let cadence = H.constructCadence (T.unpack mvmtStr, T.unpack chordStr)
      let weights = parseWeightsJson weightsStr
      
      pure (cadence, weights)

-- |Fetch outgoing transitions with the pre-aggregated corpus score.
--
-- Fast path for the wildcard composer spec (@"*"@, i.e. an empty blend):
-- every edge stores @r.confidence@, written at ingestion as exactly
-- @sum (Map.elems weights)@ ("Harmonic.Rules.Import.Graph"), which is the
-- score 'resolveWeights' computes for an empty blend. Projecting it directly
-- skips the @r.weights@ JSON payload (all corpus composers per edge, ~1MB\/
-- fetch on high-degree nodes) — measured ~30x faster and ~115x less
-- allocation per generation step.
--
-- Result contract matches @'applyComposerBlend' Map.empty <$> 'fetchTransitions'@
-- exactly: positive scores only (always true by the ingestion invariant —
-- zero-total edges are never written), sorted highest first.
--
-- Query: MATCH (c:Cadence {show: $show})-[r:NEXT]->(n:Cadence)
--        RETURN n.movement, n.chord, r.confidence
fetchTransitionsAggregate :: Text -> DbActionT [(H.Cadence, Double)]
fetchTransitionsAggregate cadenceShow = do
  let query = T.unlines
        [ "MATCH (c:Cadence {show: $show})-[r:NEXT]->(n:Cadence)"
        , "RETURN n.movement AS movement, n.chord AS chord, r.confidence AS confidence"
        ]
      params = Map.fromList [("show", A.String cadenceShow)]

  records <- runQueryP query params
  pure $ sortBy (compare `on` (Down . snd))
       $ filter ((> 0) . snd)
       $ mapMaybe parseRecord records
  where
    parseRecord :: Map Text A.Value -> Maybe (H.Cadence, Double)
    parseRecord record = do
      mvmtVal <- Map.lookup "movement" record
      chordVal <- Map.lookup "chord" record
      confVal <- Map.lookup "confidence" record

      mvmtStr <- extractText mvmtVal
      chordStr <- extractText chordVal
      conf <- extractDouble confVal

      let cadence = H.constructCadence (T.unpack mvmtStr, T.unpack chordStr)

      pure (cadence, conf)

-------------------------------------------------------------------------------
-- Weight Resolution
-------------------------------------------------------------------------------

-- |Resolve transition weights using the active composer blend.
-- 
-- For each candidate (Cadence, ComposerWeights), compute a single score
-- by multiplying each composer's edge weight by the user's blend weight
-- and summing.
--
-- Example:
--   candidate weights: {"bach": 5, "debussy": 3}
--   user blend: {"bach": 0.7, "debussy": 0.3}
--   score = 5 * 0.7 + 3 * 0.3 = 4.4
resolveWeights :: ComposerWeights -> [(a, ComposerWeights)] -> [(a, Double)]
resolveWeights blend candidates =
  let scored = map (scoreCandidate blend) candidates
      sorted = sortBy (compare `on` (Down . snd)) scored  -- Highest first
   in sorted
  where
    scoreCandidate :: ComposerWeights -> (a, ComposerWeights) -> (a, Double)
    scoreCandidate userBlend (cadence, edgeWeights)
      | Map.null userBlend =
          -- Wildcard "*": use aggregate (sum of all composer weights = r.confidence equivalent)
          (cadence, sum (Map.elems edgeWeights))
      | otherwise =
          -- Case-fold both sides so the match holds whatever case the corpus
          -- keys were written in (the corpus is lower-case) and however the
          -- blend was built (parseComposerWeights lower-cases at parse time,
          -- but a Map built by hand may have any case). Sum on collision so
          -- two case-variant keys merge rather than drop.
          let edgeLower = Map.fromListWith (+)
                            [ (T.toLower k, v) | (k, v) <- Map.toList edgeWeights ]
              score = sum
                [ userWeight * fromMaybe 0 (Map.lookup (T.toLower composer) edgeLower)
                | (composer, userWeight) <- Map.toList userBlend
                ]
           in (cadence, score)

-- |Apply composer blend to filter transitions, keeping only those with score > 0
applyComposerBlend :: ComposerWeights -> [(a, ComposerWeights)] -> [(a, Double)]
applyComposerBlend blend = filter ((> 0) . snd) . resolveWeights blend

-------------------------------------------------------------------------------
-- JSON Parsing Helpers
-------------------------------------------------------------------------------

-- |Parse the weights JSON string from Neo4j.
-- Format: @{"debussy":3.0,"stravinsky":2.0}@
parseWeightsJson :: Text -> ComposerWeights
parseWeightsJson jsonStr =
  case A.decode (BL.fromStrict $ TE.encodeUtf8 jsonStr) of
    Just (A.Object obj) ->
      Map.fromList [(Key.toText k, extractNum v) | (k, v) <- KM.toList obj]
    _ -> Map.empty
  where
    extractNum (A.Number n) = realToFrac n
    extractNum _            = 0

-------------------------------------------------------------------------------
-- Result Value Extractors
-------------------------------------------------------------------------------

extractText :: A.Value -> Maybe Text
extractText (A.String t) = Just t
extractText _            = Nothing

-- | JSON numbers carry both stored FLOATs and INTEGERs, so this covers an
-- integral-stored confidence from any past ingestion as well.
extractDouble :: A.Value -> Maybe Double
extractDouble (A.Number n) = Just (toRealFloat n)
extractDouble _            = Nothing

-------------------------------------------------------------------------------
-- Jazz (Change) Graph Queries
-------------------------------------------------------------------------------

-- | One candidate next node in the jazz graph: its @show@ key (the walk
-- state), plus the movement and anchor-relative zero-form set parsed
-- back from node properties.
data ChangeCandidate = ChangeCandidate
  { ccShow     :: Text        -- ^ Node key, e.g. @( asc 5 -> 7 )@.
  , ccMovement :: H.Movement  -- ^ Anchor motion arriving at the node.
  , ccSet      :: [Int]       -- ^ Zero-form tone set above the anchor.
  } deriving (Show, Eq)

-- | Outgoing jazz transitions with full per-composer weights — the blend
-- path, mirroring 'fetchTransitions' for the @Change@ label.
fetchChangeTransitions :: Text -> DbActionT [(ChangeCandidate, ComposerWeights)]
fetchChangeTransitions showKey = do
  let query = T.unlines
        [ "MATCH (c:Change {show: $show})-[r:NEXT]->(n:Change)"
        , "RETURN n.show AS show, n.movement AS movement, n.chord AS chord, r.weights AS weights"
        ]
  records <- runQueryP query (Map.fromList [("show", A.String showKey)])
  pure $ mapMaybe parseRecord records
  where
    parseRecord record = do
      cand <- parseCandidate record
      weightsStr <- extractText =<< Map.lookup "weights" record
      pure (cand, parseWeightsJson weightsStr)

-- | Outgoing jazz transitions on the pre-aggregated corpus score — the
-- wildcard fast path, mirroring 'fetchTransitionsAggregate'. Sorted
-- highest first.
fetchChangeAggregate :: Text -> DbActionT [(ChangeCandidate, Double)]
fetchChangeAggregate showKey = do
  let query = T.unlines
        [ "MATCH (c:Change {show: $show})-[r:NEXT]->(n:Change)"
        , "RETURN n.show AS show, n.movement AS movement, n.chord AS chord, r.confidence AS confidence"
        ]
  records <- runQueryP query (Map.fromList [("show", A.String showKey)])
  pure $ sortBy (compare `on` (Down . snd))
       $ filter ((> 0) . snd)
       $ mapMaybe parseRecord records
  where
    parseRecord record = do
      cand <- parseCandidate record
      conf <- extractDouble =<< Map.lookup "confidence" record
      pure (cand, conf)

-- | A jazz node read back from a result row's @show@, @movement@ and
-- @chord@ columns, as the ingest writes them
-- ("Harmonic.Rules.Import.Graph"); 'Nothing' when a column is missing or
-- does not parse.
parseCandidate :: Map Text A.Value -> Maybe ChangeCandidate
parseCandidate record = do
  showTxt  <- extractText =<< Map.lookup "show" record
  mvmtStr  <- extractText =<< Map.lookup "movement" record
  chordStr <- extractText =<< Map.lookup "chord" record
  mvmt     <- readMaybe (T.unpack mvmtStr)
  set      <- readMaybe (T.unpack chordStr)
  pure (ChangeCandidate showTxt mvmt set)

-- | Every jazz start candidate with its outgoing corpus mass — the
-- popularity-weighted pool the uncued 'Harmonic.Framework.Builder.genJ'
-- cue draws from (structure only: Change nodes are zero-form, the root
-- comes from the caller's tonal context). Nodes with no outgoing edges
-- are excluded — a walk could not leave them.
fetchChangeStarts :: DbActionT [(ChangeCandidate, Double)]
fetchChangeStarts = do
  let query = T.unlines
        [ "MATCH (c:Change)-[r:NEXT]->(:Change)"
        , "WITH c, sum(r.confidence) AS out"
        , "RETURN c.show AS show, c.movement AS movement, c.chord AS chord, out AS out"
        ]
  records <- runQuery query
  pure $ filter ((> 0) . snd) $ mapMaybe parseRow records
  where
    parseRow record = do
      cand <- parseCandidate record
      out  <- extractDouble =<< Map.lookup "out" record
      pure (cand, out)

-- | Resolve a cue functionality to a jazz walk-start node. Exact
-- movement+name keys are the caller's own lookup; this finds the best
-- node for a bare functionality: prefer the pedal arrival, then the
-- node with the most outgoing corpus mass.
resolveChangeCue :: Text -> DbActionT (Maybe Text)
resolveChangeCue functionality = do
  let query = T.unlines
        [ "MATCH (n:Change) WHERE n.show ENDS WITH $suffix"
        , "OPTIONAL MATCH (n)-[r:NEXT]->(:Change)"
        , "WITH n.show AS s, sum(r.confidence) AS out"
        , "RETURN s ORDER BY (CASE WHEN s STARTS WITH '( pedal' THEN 1 ELSE 0 END) DESC, out DESC"
        , "LIMIT 1"
        ]
      suffix = J.jazzKeyTail functionality
  records <- runQueryP query (Map.fromList [("suffix", A.String suffix)])
  pure $ case records of
    (r:_) -> extractText =<< Map.lookup "s" r
    []    -> Nothing

-- | Split a parsed seek blend into its (jazz, classical-steer) halves.
-- A token that is exactly a classical composer's key steers. Any other
-- token names a jazz composer when its letters
-- ('Harmonic.Rules.Import.Jazz.composerLetters', the rule jazz keys are
-- written by) match a jazz key exactly or as a substring (@"monk"@
-- matches @"theloniousmonk"@ and co-credits); its
-- weight is split equally across all matching keys. What matches neither
-- is a classical steer name. Both halves are renormalised. Classical keys
-- come first because they are whole names: @"bach"@ is a composer, and
-- only by accident four letters of @"burtbacharach"@. Pure — callers
-- resolve both key sets once ('resolveSeekSplit').
splitSeekByCorpus :: Set.Set Text -> Set.Set Text -> ComposerWeights
                  -> (ComposerWeights, ComposerWeights)
splitSeekByCorpus classicalKeys jazzKeys blend =
  let expand (tok, w)
        | Set.member tok classicalKeys = Right (tok, w)
        | Set.member jtok jazzKeys     = Left [(jtok, w)]
        | not (null subs)              = Left [ (k, w / fromIntegral (length subs)) | k <- subs ]
        | otherwise                    = Right (tok, w)
        where jtok = J.composerLetters tok
              subs = jazzCredits jazzKeys tok
      (js, cs) = partitionEithers (map expand (Map.toList blend))
  in ( normalizeWeights (Map.fromListWith (+) (concat js))
     , normalizeWeights (Map.fromList cs) )

-- The jazz keys holding a seek name's letters. A name with no letters
-- holds none.
jazzCredits :: Set.Set Text -> Text -> [Text]
jazzCredits jazzKeys tok =
  [ k | let j = J.composerLetters tok, not (T.null j)
      , k <- Set.toList jazzKeys, j `T.isInfixOf` k ]

-- | A seek blend resolved against both graphs.
data SeekSplit = SeekSplit
  { ssJazz      :: ComposerWeights   -- ^ The jazz half, renormalised.
  , ssClassical :: ComposerWeights   -- ^ The classical-steer half, renormalised.
  , ssNotes     :: [String]          -- ^ One line per name read as a classical composer that also sits inside jazz credits, and per name found in neither graph.
  }

-- | Names of a blend that are classical composers and are also found in
-- jazz credits, each with a line saying how it was read and how to ask
-- for the other.
bothCorporaNotes :: Set.Set Text -> Set.Set Text -> ComposerWeights -> [String]
bothCorporaNotes classicalKeys jazzKeys blend =
  [ "seek: \"" ++ T.unpack tok ++ "\" read as the classical composer, who steers the jazz walk — for the jazz credit write "
    ++ T.unpack (T.intercalate " or " (map (\k -> "\"" <> k <> "\"") (take 3 credits)))
  | tok <- Map.keys blend
  , Set.member tok classicalKeys
  , let credits = filter (/= tok) (jazzCredits jazzKeys tok)
  , not (null credits) ]

-- | Names of a blend that are in neither graph: no classical composer has
-- the key and no jazz credit holds it. Such a name steers nothing, so the
-- walk it was meant to shape runs without it.
unmatchedNotes :: Set.Set Text -> Set.Set Text -> ComposerWeights -> [String]
unmatchedNotes classicalKeys jazzKeys blend =
  [ "⚠ seek: \"" ++ T.unpack tok ++ "\" matched no composer in either corpus — check the spelling against"
    ++ " documents/COMPOSERS.md (the walk continues without it)"
  | tok <- Map.keys blend
  , not (Set.member tok classicalKeys)
  , null (jazzCredits jazzKeys tok) ]

-- | 'splitSeekByCorpus' against the live graphs: which of the blend's
-- names are classical composers, and every jazz key. An empty blend asks
-- nothing.
resolveSeekSplit :: ComposerWeights -> DbActionT SeekSplit
resolveSeekSplit blend
  | Map.null blend = pure (SeekSplit Map.empty Map.empty [])
  | otherwise = do
      classical <- Set.fromList <$> filterM isClassicalComposer (Map.keys blend)
      jazzKeys  <- fetchJazzComposers
      let (jazz, steer) = splitSeekByCorpus classical jazzKeys blend
      pure (SeekSplit jazz steer (bothCorporaNotes classical jazzKeys blend
                                  ++ unmatchedNotes classical jazzKeys blend))

-- | Whether a lower-cased name is a composer key of the classical graph:
-- one edge carrying it is enough, so the scan stops at the first.
isClassicalComposer :: Text -> DbActionT Bool
isClassicalComposer name = do
  records <- runQueryP
    "MATCH (:Cadence)-[r:NEXT]->(:Cadence) WHERE r.weights CONTAINS $needle RETURN 1 AS hit LIMIT 1"
    (Map.fromList [("needle", A.String ("\"" <> name <> "\":"))])
  pure (not (null records))

-- | Every composer key present in the jazz graph — the corpus membership
-- test that splits a mixed seek spec into its jazz-blend and
-- classical-steer halves. One scan of the (small) @Change@ edge set,
-- keys unioned client-side.
fetchJazzComposers :: DbActionT (Set.Set Text)
fetchJazzComposers = do
  records <- runQuery "MATCH (:Change)-[r:NEXT]->(:Change) RETURN r.weights AS w"
  pure $ Set.fromList
    [ T.toLower k
    | record <- records
    , Just wtxt <- [extractText =<< Map.lookup "w" record]
    , k <- Map.keys (parseWeightsJson wtxt)
    ]
