-- |
-- Module      : Harmonic.Interface.Tidal.Ornament
-- Description : Baroque keyboard ornaments as a sign row over a degree line
--
-- @orn signs degs@ realises the ornament signs of a score line. The sign row
-- is a pattern of words aligned over the degree row it decorates, @~@ where a
-- note carries none:
--
-- @
-- ,harpsichord' M 1 "mf" k $ orn "[~  tr ~ . ~ ~ mor]/8"
--                                "[12 9 11 . 12 7 9]/8"
-- @
--
-- A degree whose onset carries a sign is replaced, inside its own span, by the
-- ornament's notes; every other degree passes through unchanged. The ornament
-- is written in degree space: @d+1@ and @d-1@ are the neighbouring steps of the
-- layer the line reads, so on the M layer the auxiliary is always the step of
-- the current key state (a trill on D takes E-flat in G minor and E in G major,
-- Nandi IV-14). Each ornament note carries the positions of both words, so the
-- editor lights the sign as it sounds.
--
-- 'orn' takes a cycle as the crotchet: a trill or mordent moves in 32nds (1/8
-- cycle), a turn, slide or arpeggio in 16ths (1/4 cycle), as in Nandi's
-- realisations, and each closes up on a note too short for it. Where a bar is
-- stretched to four cycles, 'ornAt' takes the crotchet's length in cycles
-- first: 2 in a 2/4 bar, 4/3 in 3/4, a pattern where bar lengths vary.
--
-- +--------+------------------------------------------------------------------+
-- | sign   | realisation (main note @d@)                                      |
-- +========+==================================================================+
-- | tr     | upper-note trill: d+1 d … through the first 3/4 of the note, at  |
-- |        | least four notes, the last @d@ held to the end (IV-6)            |
-- | trt    | the same trill, held, closed by a termination d-1 d (IV-7)       |
-- | trm    | main-note trill: d d+1 … , ending on @d@ held (IV-9)             |
-- | mor    | mordent: d d-1 at a 32nd each, then @d@ held (IV-18)             |
-- | turn   | d+1 d d-1 at a 16th each, then @d@ held (IV-31)                  |
-- | app    | appoggiatura from above: d+1 for half the note, then @d@ (IV-19) |
-- | pdv    | port de voix, the appoggiatura from below: d-1, then @d@ (IV-20) |
-- | acc    | acciaccatura: d-1 struck with @d@ and released after 1/8 (IV-23) |
-- | sl     | slide from below: d-2 d-1 at a 16th each, then @d@ (IV-32)       |
-- | sld    | slide from above: d+2 d+1, then @d@ (IV-32)                      |
-- | arp    | a chord's notes enter a 16th apart, from the bottom, each held   |
-- |        | to the chord's end (IV-25)                                       |
-- | arpd   | the same from the top (IV-26)                                    |
-- +--------+------------------------------------------------------------------+
--
-- On a chord, every sign but @arp@ and @arpd@ ornaments the highest note and
-- leaves the others held. A word the table does not know leaves its note
-- as written: an error here would be raised while the piece plays, where it
-- stops every stream. 'ornSigns' lists the words.
module Harmonic.Interface.Tidal.Ornament
  ( orn
  , ornAt
  , ornSigns
  , figure
  ) where

import Data.List (sort)
import Data.Maybe (listToMaybe)
import Sound.Tidal.Context (Pattern(..), Time, ArcF(..), EventF(..), Context(..), queryArc, sect)

-- | The words 'orn' reads.
ornSigns :: [String]
ornSigns = ["tr", "trt", "trm", "mor", "turn", "app", "pdv", "acc", "sl", "sld", "arp", "arpd"]

-- | Realise the signs of the first pattern on the degrees of the second.
orn :: Pattern String -> Pattern Int -> Pattern Int
orn = ornAt 1

-- | 'orn' with the crotchet's length in cycles, read at each note's onset.
ornAt :: Pattern Time -> Pattern String -> Pattern Int -> Pattern Int
ornAt beat signs degs = degs { query = q, pureValue = Nothing }
  where
    q st = concatMap expand (query degs st)
    expand e = case signAt (start w) of
      Nothing -> [e]
      Just s  ->
        [ Event { context = Context (contextPosition (context e) ++ contextPosition (context s))
                 , whole   = Just sub
                 , part    = p
                 , value   = value e + off }
        | (a, b, off) <- figure (beatAt (start w)) (value s) (rank (start w) (value e)) (stop w - start w)
        , let sub = Arc (start w + a) (start w + b)
        , Just p <- [subArc sub (part e)] ]
      where
        w = maybe (part e) id (whole e)
    -- the sign whose word begins where the note does
    signAt t = listToMaybe [ s | s <- queryArc signs (Arc t t), fmap start (whole s) == Just t ]
    beatAt t = maybe 1 value (listToMaybe (queryArc beat (Arc t t)))
    -- the note's place in its chord: its index from the bottom, the chord's size
    rank t d =
      let chord = sort [ value x | x <- queryArc degs (Arc t t), fmap start (whole x) == Just t ]
      in (length (takeWhile (< d) chord), length chord)
    subArc a b
      | start s' < stop s' || (start s' == stop s' && start a == start b) = Just s'
      | otherwise = Nothing
      where s' = sect a b

-- | The notes of an ornament on a note of length @len@: (onset, offset, step
-- from the main note), times from the note's onset, @beat@ being the crotchet's
-- length in cycles. The rank is the note's
-- index from the bottom of its chord and the chord's size.
figure :: Time -> String -> (Int, Int) -> Time -> [(Time, Time, Int)]
figure beat sign (i, n) len = case sign of
  "arp"  -> [ (min len (sixteenth * fromIntegral i), len, 0) ]
  "arpd" -> [ (min len (sixteenth * fromIntegral (n - 1 - i)), len, 0) ]
  _ | i < n - 1 -> [ (0, len, 0) ]                    -- a lower chord note is held
  "tr"   -> trill [1, 0] 4 []
  "trt"  -> trill [1, 0] 4 [-1, 0]
  "trm"  -> trill [0, 1] 5 []
  "mor"  -> run [0, -1] thirtySecond
  "turn" -> run [1, 0, -1] sixteenth
  "app"  -> [ (0, len / 2, 1), (len / 2, len, 0) ]
  "pdv"  -> [ (0, len / 2, -1), (len / 2, len, 0) ]
  "acc"  -> [ (0, min len thirtySecond, -1), (0, len, 0) ]
  "sl"   -> run [-2, -1] sixteenth
  "sld"  -> run [2, 1] sixteenth
  _      -> [ (0, len, 0) ]                           -- a word that is no sign: the note as written
  where
    thirtySecond = beat / 8
    sixteenth    = beat / 4
    -- Alternate the steps through the first 3/4 of the note, ending on the main
    -- note (at least @least@ notes, closed up on a short note), hold it, and
    -- end with the termination's steps in the note's last notes.
    trill alt least term =
      let d     = min thirtySecond (len / fromIntegral (least + length term))
          fits  = floor (len * 3 / 4 / d) :: Int
          top   = max least fits
          m     = if alt !! ((top - 1) `mod` 2) == 0 then top else top - 1   -- end on the main note
          steps = take m (cycle alt)
          tailT = fromIntegral (length term) * d
          held  = len - tailT
          body  = [ (fromIntegral j * d, if j == m - 1 then max (fromIntegral m * d) held else fromIntegral (j + 1) * d, s)
                  | (j, s) <- zip [0 ..] steps ]
      in body ++ [ (held + fromIntegral j * d, held + fromIntegral (j + 1) * d, s) | (j, s) <- zip [0 :: Int ..] term ]
    -- the steps at note length @d@ (closed up to fit), then the main note held to the end
    run steps d =
      let d' = min d (len / fromIntegral (length steps + 1))
          k  = fromIntegral (length steps) * d'
      in [ (fromIntegral j * d', fromIntegral (j + 1) * d', s) | (j, s) <- zip [0 :: Int ..] steps ] ++ [(k, len, 0)]
