-- |
-- Module      : Harmonic.Interface.Tidal.Continuo
-- Description : A continuo part realised from the chord states of a progression
--
-- The engine behind the @Continuo@, @Basso@ and @Basso8vb@ voices of
-- "Harmonic.Interface.Tidal.Orchestra". The harmony is whatever chord the
-- launcher's selection holds at each moment, with no key signature and no
-- written bass:
--
-- * 'chordSpans' reads when each selected chord sounds, over one period;
-- * 'upperParts' voices the right hand over the whole loop by Nivers's rules
--   (1689): hold or step, no consecutive fifths or octaves, against the bass
--   unless it moves a fourth, close together and close to the bass;
-- * 'bassNotes' places the chord basses and 'walk' joins them through the
--   state's own scale;
-- * @voiced@ plays each chord in a style, with its suspension;
-- * 'continuoLine' puts them together.
--
-- Given Nivers's chord and the next bass, these weights choose his own next
-- chord in 70% of the 676 changes of his realisations, and in 79% of those
-- where it lies in the register kept here, E3 to E5.
module Harmonic.Interface.Tidal.Continuo
  ( Hands(..)
  , continuoLine
    -- * Internal (for testing only)
  , chordSpans
  , upperParts
  , bassNotes
  , walk
  , close
  ) where

import Data.Foldable (toList)
import Data.List (minimumBy, nub, sort, sortOn, zipWith4)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Set as Set
import qualified Data.Vector as V
import Sound.Tidal.Context
  ( Pattern(..), ControlPattern, State(..), Time, ArcF(..), EventF(..), Context(..), Note(..), Value(..)
  , innerJoin, mask, pF, queryArc, silence, stack, subArc, (|*) )

import Harmonic.Evaluation.Analysis.KeyArea (barPalettes)
import Harmonic.Evaluation.Scoring.VoiceLeading (parallels)
import Harmonic.Interface.Tidal.Bridge (VoiceFunction, lookupChordAt)
import Harmonic.Interface.Tidal.Form (IK, Kinetics(..), inBand, pieceClock)
import Harmonic.Interface.Tidal.Ornament (figure)
import qualified Harmonic.Rules.Types.Harmony as H
import qualified Harmonic.Rules.Types.Pitch as Pt
import qualified Harmonic.Rules.Types.Progression as P
import qualified Harmonic.Rules.Types.ProgressionContext as PC

-- | Which part of the realisation an instrument plays.
data Hands = BothHands | BassOnly deriving (Eq, Show)

-------------------------------------------------------------------------------
-- When each chord sounds
-------------------------------------------------------------------------------

-- | One period of a chord selection: its length and the (start, end, selector)
-- spans in it, in cycles. A selection may hold a chord for part of a bar or
-- for several; a rest has no span, and nothing is realised over it. The
-- period is the shortest repeating whole number of bars up to 64; a
-- selection with none (random, or longer) is Nothing.
chordSpans :: Pattern Int -> Maybe (Time, [(Time, Time, Int)])
chordSpans pat = listToMaybe
  [ (p, cut 0 p) | n <- [1 .. 64 :: Int], let p = 4 * fromIntegral n, cut 0 (horizon - p) == cut p horizon ]
  where
    horizon = 512
    segs = fill 0 (sortOn (\(s, _, _) -> s) [ (start (part e), stop (part e), value e) | e <- queryArc pat (Arc 0 horizon) ])
    fill _ [] = []
    fill t ((s, e, v) : rest)
      | e <= t    = fill t rest
      | s > t     = fill s ((s, e, v) : rest)
      | otherwise = (t, e, v) : fill e rest
    cut a b = merge [ (max a s - a, min b e - a, v) | (s, e, v) <- segs, e > a, s < b ]
    merge ((a, b, v) : (c, d, w) : rest) | v == w && b == c = merge ((a, d, v) : rest)
    merge (x : rest) = x : merge rest
    merge []         = []

-------------------------------------------------------------------------------
-- The right hand
-------------------------------------------------------------------------------

-- | Three notes above each bass over a loop of (bass, chord tones), lowest
-- first. The loop is solved three times over and the middle kept, so the last
-- chord leads into the first.
upperParts :: [(Int, [Int])] -> [[Int]]
upperParts chords = case concat (replicate 3 [ (b, options b pcs) | (b, pcs) <- chords ]) of
  []              -> []
  (b1, os1) : rest -> take n (drop n (reverse (path (foldl' step (b1, [ (c, u, [u]) | (c, u) <- os1 ]) rest))))
  where
    n = length chords
    path (_, states) = let (_, _, us) = minimumBy (comparing (\(c, _, _) -> c)) states in us
    step (b0, states) (b, os) =
      (b, [ let (c, us) = minimumBy (comparing fst) [ (c0 + moveCost (b0, u0) (b, u), us0) | (c0, u0, us0) <- states ]
            in (c + own, u, u : us)
          | (own, u) <- os ])

-- Three-note voicings of a chord over its bass with their own cost, the best
-- 24: every tone but the bass's sounds, or where there are more than three,
-- the third and the seventh are missed most.
options :: Int -> [Int] -> [(Double, [Int])]
options b pcs = case take 24 (sortOn fst scored) of
  [] -> [ (0, []) ]
  os -> os
  where
    tones  = nub (map (`mod` 12) pcs)
    others = filter (/= b `mod` 12) tones
    notes  = [ p | p <- [max 52 (b + 3) .. 76], p `mod` 12 `elem` tones ]
    scored = [ (placing b u + missing u, u)
             | x <- notes, y <- notes, y > x, z <- notes, z > y, z - x <= 16
             , let u = [x, y, z], length others > 3 || all (`elem` map (`mod` 12) u) others ]
    missing u = sum [ if (o - b) `mod` 12 `elem` [3, 4, 10, 11] then 6 else 2
                    | length others > 3, o <- others, o `notElem` map (`mod` 12) u ]

-- A voicing's own cost: wide gaps, and parts far from the bass.
placing :: Int -> [Int] -> Double
placing b u = sum [ fromIntegral (max 0 (q - p - 7)) | (p, q) <- zip u (drop 1 u) ]
            + 0.3 * fromIntegral (max 0 (minimum u - b - 12))
            + 0.1 * abs (fromIntegral (sum u) / fromIntegral (length u) - 63)

-- The cost of moving from one (bass, upper parts) to the next.
moveCost :: (Int, [Int]) -> (Int, [Int]) -> Double
moveCost (b0, u0) (b, u)
  | null u0 || null u = 0
  | otherwise = fromIntegral (sum (map abs ds) + sum [ max 0 (abs d - 4) | d <- ds ] + 30 * parallels (b0 : u0) (b : u))
              + (if (b - b0) * sum ds > 0 && abs (b - b0) /= 5 then 3 else 0)
  where ds = zipWith (-) u u0

-------------------------------------------------------------------------------
-- The bass
-------------------------------------------------------------------------------

-- The register of the bass line, E2 to C4.
bassLow, bassHigh :: Int
bassLow  = 40
bassHigh = 60

-- | Each bass pitch class of a loop at the octave that moves least, around
-- B2.
bassNotes :: [Int] -> [Int]
bassNotes pcs = case concat (replicate 3 [ [ p | p <- [bassLow .. bassHigh - 3], p `mod` 12 == pc `mod` 12 ] | pc <- pcs ]) of
  []       -> []
  ps1 : rest -> take n (drop n (reverse (snd (minimumBy (comparing fst) (foldl' step [ (home p, [p]) | p <- ps1 ] rest)))))
  where
    n = length pcs
    home p = 0.3 * abs (fromIntegral p - 47) :: Double
    step paths ps =
      [ minimumBy (comparing fst) [ (c + home p + fromIntegral (abs (p - q)), p : q : rest) | (c, q : rest) <- paths ] | p <- ps ]

-- | A line from a bass note towards the next chord's: the note itself, then one
-- note for each weight (how much its beat wants a chord tone), through the
-- scale. A note foreign to the chord passes by step and off the strong beats.
--
-- A running line, in quarters or faster, is priced apart. With the costs of the
-- slower one it plays little but scales. The bass lines of Nivers and of Nandi's
-- examples, in quarters or faster, and these costs on 80 generated progressions:
--
-- >                      step   third   4th or 5th
-- > the books             59%    13%       13%        (the rest repeats, octaves and wider)
-- > slower line's costs   93%     5%        2%
-- > running costs         65%    14%       21%
--
-- The balance is fine: a step's cost 0.5 higher makes thirds the commonest move,
-- and 0.5 lower brings most of the scales back.
walk :: Bool -> [Int] -> [Int] -> Int -> Int -> [Double] -> [Int]
walk running scalePCs chord from to weights = from : drop 1 (reverse (snd best))
  where
    tones = map (`mod` 12) chord
    isChord p = p `mod` 12 `elem` tones
    pool = [ (p, isChord p) | p <- [bassLow .. bassHigh], p `mod` 12 `elem` tones || p `mod` 12 `elem` map (`mod` 12) scalePCs ]
    start0 = Map.singleton (from, 0 :: Int) (0 :: Double, [from])
    final  = foldl' next start0 weights
    best = snd (minimumBy (comparing fst) [ (c + leap p (isChord p) d to, (c, us)) | ((p, d), (c, us)) <- Map.toList final ])
    next states w = Map.fromListWith (\a b -> if fst a <= fst b then a else b)
      [ ((q, heading (q - p)), (c + leap p inP d q + (if inQ then 0 else w) + 0.05 * fromIntegral (abs (q - from)), q : us))
      | ((p, d), (c, us)) <- Map.toList states, let inP = isChord p, (q, inQ) <- pool ]
    -- the way a line last moved, 2 for a running line's leap
    heading m | running && abs m > 2 = 2 * signum m
              | otherwise            = signum m
    leap p inP d q =
      let m = abs (q - p)
          back = d /= 0 && signum (q - p) == negate (signum d)
          turn | abs d == 2 = if back || m == 0 then 0 else 2      -- a leap is followed by a move back
               | back && m <= 2 = 1
               | otherwise = 0
          left = if not inP && m > 2 then 4 else 0
          size | m == 0    = if running then 3 else 4
               | m <= 2    = if running then 1.5 else 0
               | m <= 4    = 2
               | m == 5 || m == 7 = 2
               | m == 12   = 3
               | otherwise = 9
      in size + turn + left :: Double

-------------------------------------------------------------------------------
-- The part
-------------------------------------------------------------------------------

-- A note with the ornament it can take and the scale that ornament moves in.
data Played = Played
  { pOn, pOff :: !Time
  , pMidi     :: !Int
  , pRank     :: !Int          -- 0 the bass; 1 2 3 the upper parts, in the order they stay as the texture thins
  , pStrong   :: !Bool
  , pSign     :: !String       -- "" takes none
  , pScale    :: [Int]
  }

-- One striking of a chord, which a style turns into notes.
data Stroke = Stroke
  { sOn, sOff :: !Time
  , sStrong   :: !Bool
  , sPlace    :: !Time         -- where the chord begins, the place its passing notes are drawn by
  , sBass     :: !Int
  , sParts    :: [(Int, Int)]  -- the upper parts, lowest first: pitch and rank
  , sBefore   :: [Int]         -- the parts of the chord before, on a chord's first stroke
  , sAfter    :: [Int]         -- the parts of the next chord, on its last
  , sFoot     :: Int           -- the bass line's note at this stroke
  , sLeft     :: [Int]         -- the chord before in the left hand, on a chord's first stroke
  , sTones    :: [Int]         -- pitch classes of the chord
  , sScale    :: [Int]
  , sOctave   :: !Bool         -- may take the bass an octave up when loud
  }

-- A progression's loop: its length, its chords and its bass at each note value.
-- A selection with no loop has the bass and chord of every bar of the
-- progression instead, struck wherever that bar is selected.
data Realised = Realised
  { rPeriod  :: !Time
  , rStrokes :: [(Int, [Stroke])]
  , rBass    :: [(Int, [Played])]
  , rLive    :: Maybe (V.Vector (Played, Stroke))        -- each a bar's note and chord, timed where it is struck
  }

-- The note values a line may ask for: notes to the bar.
noteValues :: [Int]
noteValues = [1, 2, 3, 4, 6, 8, 12, 16]

-- | The continuo of the progression selected in the 'IK', on the bass a voice
-- function chooses: the note values of the chords and of the bass (notes to the
-- bar), the style of the chords, and the shares of chords suspended and of notes
-- ornamented. A chord or bass note is struck at every change of chord whatever
-- its value. A selection with no steps (a continuous one, such as @irand@) has
-- no changes to strike: it is read at each note of the value.
--
-- The texture follows the form's dynamic, a note fewer off the strong beats.
-- The settings are read on the line's own clock, and the harmony on the piece's.
continuoLine :: Hands -> (Double, Double) -> IK -> PC.Layer -> VoiceFunction
             -> Pattern Int -> Pattern Int -> Pattern String -> Pattern Double -> Pattern Double -> ControlPattern
continuoLine hands band (kin, chordPat) lyr vf chordsP bassP styleP suspendP gracesP =
  forced `seq` (|* pF "amp" (kDynamic kin)) (mask (fmap (inBand band) (kSignal kin)) line)
  where
    cache   = [ (ctx, realise hands lyr vf chordPat ctx) | ctx <- kProgs kin ]
    forced  = sum [ n | (_, r) <- cache, v <- noteValues
                      , n <- map pMidi (at v (rBass r)) ++ [ m | x <- at v (rStrokes r), (m, _) <- sParts x ] ]
    at v = fromMaybe [] . lookup v
    found ctx = fromMaybe (realise hands lyr vf chordPat ctx) (lookup ctx cache)
    line = innerJoin $ fmap (\g -> if hands == BassOnly then bassLine bassP g else innerJoin (fmap (`together` g) styleP)) gracesP
    -- the two hands of a style
    together y g = case y of
      "alberti" -> chords y g                                  -- the figure is the bass
      "sweep"   -> let b = bassLine bassP g in stack [b, chords y g `clearOf` b]
      _ | y `elem` ["broken", "brise"] -> stack [bassLine chordsP g, chords y g]      -- a bass note to each figure
        | otherwise                    -> stack [bassLine bassP g, chords y g]
    bassLine vals g = sounding vals $ \v r -> case rLive r of
      Just bars_ -> struck v (\i on off -> [(fst (bars_ V.! (i `mod` V.length bars_))) { pOn = on, pOff = off }])
      Nothing    -> looped (rPeriod r) pOn pOff (graced g) (at v (rBass r))
    chords y g = innerJoin $ fmap (\h -> sounding chordsP $ \v r -> case rLive r of
      Just bars_ -> struck v (\i on off -> voiced y 0 (snd (bars_ V.! (i `mod` V.length bars_))) { sOn = on, sOff = off })
      Nothing    -> looped (rPeriod r) sOn sOff (concatMap (graced g) . voiced y h) (at v (rStrokes r))) suspendP
    sounding vals notesOf = innerJoin $ fmap (\v ->
      if v `notElem` noteValues then silence
      else pieceClock (innerJoin (fmap (\ctx -> play (kDynamic kin) (notesOf v (found ctx))) (kProg kin)))) vals
    -- the notes of what could sound in an arc, made at their place in the loop
    looped period on off notesOf xs a b =
      [ p { pOn = pOn p + o, pOff = pOff p + o }
      | k <- [floor (a / period) .. floor (b / period) :: Int], let o = fromIntegral k * period
      , x <- xs, on x + o <= b, off x + o >= a, p <- notesOf x ]
    -- the selected bar's notes at each place of the grid, and wherever the
    -- selection steps to another chord between two places; each lasts until
    -- the next, at its real length, so a style spreads and fills it as it
    -- does in a loop
    struck v notesOf a b =
      let d       = 4 / fromIntegral v :: Time
          lo      = fromIntegral (floor (a / d) :: Int) * d
          hi      = fromIntegral (floor (b / d) :: Int) * d + d
          sel t   = lookupChordAt t (fmap (subtract 1) chordPat)
          places  = takeWhile (<= hi) (iterate (+ d) lo)
          -- where a selected chord begins, and where one ends: after it
          -- comes another, or a rest, in which nothing is struck
          steps_  = [ t | e <- queryArc chordPat (Arc lo hi), Just w <- [whole e], t <- [start w, stop w], t > lo, t < hi ]
          points  = Set.toAscList (Set.fromList (places ++ steps_))
          strikes = [ t | (t, before) <- zip points (Nothing : map Just points)
                        , t `elem` places || maybe True (\q -> sel q /= sel t) before ]
      in concat [ notesOf i t next | (t, next) <- zip strikes (drop 1 strikes), Just i <- [sel t] ]

-------------------------------------------------------------------------------
-- Styles
-------------------------------------------------------------------------------

-- | Figures of three notes: (note, start, end) in shares of the stroke, the notes
-- being the lowest, middle and highest (0 1 2) of the right hand, or of the left
-- hand in @alberti@. A figure fills one stroke.
--
-- 'continuoLine' gives each its bass: @broken@ and @brise@ one bass note to a
-- figure, @alberti@ none, its lowest note being the bass.
figures :: [(String, [(Int, Time, Time)])]
figures =
  [ ("broken",  [ (0, 1/4, 1/2), (2, 1/2, 3/4), (0, 3/4, 1) ])      -- Bach, Nandi's Fig. 44
  , ("brise",   [ (0, 1/8, 1), (1, 1/4, 1), (2, 3/8, 1) ])          -- Reincken, Fig. 68
  , ("alberti", [ (0, 0, 1/4), (2, 1/4, 1/2), (1, 1/2, 3/4), (2, 3/4, 1) ])
  ]

-- | Two notes of a chord close above its bass. Of more than two, the third and
-- the seventh.
close :: Int -> [Int] -> [Int]
close b pcs = sort (take 2 (sortOn need [ q | q <- [b + 1 .. b + 11], q `mod` 12 `elem` pcs ] ++ [b + 12, b + 24]))
  where need q | q - b `elem` [3, 4]   = 0 :: Int
               | q - b `elem` [10, 11] = 1
               | q - b `elem` [6, 7, 8] = 2
               | otherwise             = 3

-- | A chord's notes in a style, with a share of chords suspended. A name that is
-- no style plays @plain@, the chord struck together.
voiced :: String -> Double -> Stroke -> [Played]
voiced name share s
  | name == "sweep" = [ note_ (at x) (at y) m 0 "" | (x, y, m) <- swept ]
  | Just written <- lookup name figures, length hand == 3 =
    -- a figure that leaves the suspended part out gives it the top part's notes
    let figure_ = case held of
          Just (i, _) | i `notElem` [ p | (p, _, _) <- written ] -> [ (if p == 2 then i else p, x, y) | (p, x, y) <- written ]
          _ -> written
    in concat [ [ note_ x y m 0 "" | (x, y, m) <- delayed j (length [ () | (i, _, _) <- figure_, i == j ]) (length [ () | (i, f, _) <- figure_, i == j, f < from ]) (at from) (at to) (hand !! j) ]
              | (j, from, to) <- figure_ ]
       -- the left hand's second note, late in the bar
       ++ [ note_ (at (3/4)) (sOff s) q 0 "" | name == "brise", q <- take 1 [ q | q <- [sFoot s + 3 .. minimum hand - 1], q `mod` 12 `elem` sTones s ] ]
  | otherwise = [ Played (sOn s + 1 / 64) (sOff s) (sBass s + 12) 4 (sStrong s) "" [] | sOctave s, sBass s + 12 < minimum (99 : map fst parts) - 2 ]
       ++ concat [ plain j m r | (j, (m, r)) <- zip [0 ..] parts ]
  where
    parts = sParts s
    len   = sOff s - sOn s
    at x  = sOn s + x * len
    note_ x y m r = \sg -> Played x y m r (sStrong s) sg (sScale s)
    hand | name == "alberti" = sBass s : close (sBass s) (sTones s)
         | otherwise         = map fst parts

    -- the chord's notes from the bass up, over the top and back, the last held:
    -- Nandi's Fig. 34, sixteen sixteenths to a whole note
    swept = let up = take 8 [ q | q <- [sBass s .. 89], q == sBass s || q `mod` 12 `elem` sTones s ]
                ms = up ++ drop 1 (reverse up)
                d  = 1 / fromIntegral (length ms + 1)
            in [ (i * d, if n == length ms then 1 else (i + 1) * d, m) | (n, m) <- zip [1 ..] ms, let i = fromIntegral (n - 1) ]

    -- the suspension: a part that held a dissonance steps down to its note
    before j | name == "alberti" = if j == 0 then [] else sLeft s
             | otherwise         = take 1 (drop j (sBefore s))
    held = listToMaybe
      [ (j, o) | share > 0, chance (sPlace s) 5 < share, (j, m) <- zip [0 ..] hand, o <- before j
               , o - m `elem` [1, 2], (o - sBass s) `mod` 12 `elem` [1, 2, 5, 10, 11], o `mod` 12 `notElem` sTones s
               , and [ m `mod` 12 /= q `mod` 12 | (i, q) <- zip [0 :: Int ..] hand, i /= j ] ]
    -- its first note in the figure is the old one; a part that sounds once holds it for half its length
    delayed :: Int -> Int -> Int -> Time -> Time -> Int -> [(Time, Time, Int)]
    delayed j times earlier x y m = case held of
      Just (i, o) | i == j, earlier == 0 -> if times > 1 then [(x, y, o)] else [(x, (x + y) / 2, o), ((x + y) / 2, y, m)]
      _ -> [(x, y, m)]

    plain j m r
      | Just (i, o) <- held, i == j = let half = sOn s + len / 2 in [ note_ on half o r "", note_ half (sOff s) m r "" ]
      | Just q <- listToMaybe (drop j (sAfter s)) >>= passing m, len >= 1, chance (sPlace s) j < 0.6
          = [ note_ on turnAt m r "", note_ turnAt (sOff s) q r "" ]
      | otherwise = [ note_ on (sOff s) m r sign ]
      where
        on     = sOn s + fromIntegral (j + 1) / 32           -- spread from the bass up
        turnAt = sOff s - min 1 (len / 2)
        sign   = if j == length parts - 1 && not (null (sAfter s)) && len >= 1 && (m - sBass s) `mod` 12 `elem` [3, 4, 8, 9] then "tr" else ""
    -- a scale note filling a third on the way to the next chord
    passing m w | abs (w - m) `elem` [3, 4] = listToMaybe [ q | q <- [min m w + 1 .. max m w - 1], q `mod` 12 `elem` sScale s ]
                | otherwise = Nothing

-- A line without the notes another is already holding. Both play on one MIDI
-- channel, where a second stroke of a sounding note ends the first.
--
-- The other line is asked under the same query state, so both are read on
-- one clock: in a score block that state carries the block's place in the
-- piece, and without it the other line would answer for a different bar.
clearOf :: ControlPattern -> ControlPattern -> ControlPattern
clearOf line other = line { query = \st -> filter (free st) (query line st), pureValue = Nothing }
  where free st e = case whole e of
          Just w  -> Map.lookup "note" (value e) `notElem`
                       [ Map.lookup "note" (value x) | x <- query other st { arc = Arc (start w) (start w) } ]
          Nothing -> True

-- Notes as a pattern, thinned to the dynamic at each onset.
play :: Pattern Double -> (Time -> Time -> [Played]) -> ControlPattern
play dynP notesIn = Pattern q Nothing Nothing
  where
    q st =
      let Arc a b = arc st
      in [ Event (Context []) (Just w) pt (Map.singleton "note" (VN (Note (fromIntegral (pMidi p - 60)))))
         | p <- notesIn a b, let w = Arc (pOn p) (pOff p)
         , start w < stop w, start w < b || (a == b && start w == a), stop w > a
         , Just pt <- [subArc (Arc a b) w]
         , pRank p == 0 || pRank p <= texture (start w) (pStrong p) ]
    -- upper notes at a dynamic, one fewer off the strong beats
    texture t strong = case queryArc dynP (Arc t t) of
      (e : _) -> let n | value e < 0.35 = 2
                       | value e < 0.8  = 3
                       | otherwise      = 4
                 in if strong then n else n - 1
      []      -> 3

-- A note with its ornament where its turn comes up, in the notes of its scale.
graced :: Double -> Played -> [Played]
graced g p
  | null (pSign p) || g <= 0 || chance (pOn p) (pRank p) >= g = [p]
  | otherwise = [ p { pOn = pOn p + a, pOff = pOn p + b, pMidi = stepFrom (pScale p) (pMidi p) s }
                | (a, b, s) <- figure 1 (pSign p) (0, 1) (pOff p - pOn p) ]

-- A fixed number in [0,1) for a place in the loop, so a line is the same on
-- every query and every time round.
chance :: Time -> Int -> Double
chance t k = let x = fromRational (toRational t) * 0.754877666 + fromIntegral k * 0.569840291 :: Double
             in x - fromIntegral (floor x :: Int)

-- The scale note a number of steps from a pitch.
stepFrom :: [Int] -> Int -> Int -> Int
stepFrom pcs p k
  | k == 0 || null pcs = p
  | k > 0     = [ q | q <- [p + 1 ..], inScale q ] !! (k - 1)
  | otherwise = [ q | q <- [p - 1, p - 2 ..], inScale q ] !! (negate k - 1)
  where inScale q = q `mod` 12 `elem` pcs

-- The realisation of one progression under a chord selection.
realise :: Hands -> PC.Layer -> VoiceFunction -> Pattern Int -> PC.ProgressionContext -> Realised
realise hands lyr vf chordPat ctx
  | nBars == 0 = Realised 4 [] [] Nothing
  | otherwise  = Realised period (if hands == BothHands then [ (v, concat (zipWith4 (strokesAt v) [0 ..] spans uppers line)) | (v, line) <- bassLines ] else [])
                                 [ (v, concat line) | (v, line) <- bassLines ]
                                 (maybe (Just live) (const Nothing) found)
  where
    prog   = PC.layer lyr ctx
    states = V.fromList (toList (P.unProgression prog))
    nBars  = V.length states
    tones  = V.map (\cs -> let r = rootPC cs in [ (r + Pt.unPitchClass i) `mod` 12 | i <- H.cadenceIntervals (H.stateCadence cs) ]) states
    rootPC cs = Pt.unPitchClass (Pt.pitchClass (H.stateCadenceRoot cs))
    -- A voicing of five or more tones is a scale lattice, whose lowest note is
    -- not the bass, so there the state's own bass stands.
    basses | any ((>= 5) . length) tones = V.map rootPC states
           | otherwise = V.fromList [ if null v then 0 else minimum v `mod` 12 | v <- vf prog ]
    -- M where it is a scale, else the scale the analysis hears in the bar.
    mode   = PC.modeLayer ctx
    modeSets = [ [ (rootPC cs + Pt.unPitchClass i) `mod` 12 | i <- H.cadenceIntervals (H.stateCadence cs) ] | cs <- toList (P.unProgression mode) ]
    scales | PC.pcFamily ctx /= PC.FPoly && all ((>= 5) . length) modeSets = V.fromList modeSets
           | otherwise = V.map Set.toList (barPalettes (PC.triadLayer ctx))

    found = chordSpans chordPat
    (period, spans) = fromMaybe (4 * fromIntegral nBars, [ (4 * fromIntegral i, 4 * fromIntegral i + 4, i + 1) | i <- [0 .. nBars - 1] ]) found
    live = V.fromList [ ( Played 0 1 b 0 True "" []
                        , Stroke 0 1 True 0 b [ (u, r) | hands == BothHands, (u, r) <- zip us (order (tones V.! i) b us) ] [] [] b [] (tones V.! i) [] False )
                      | (i, b, us) <- zip3 [0 ..] bassSeq uppers ]
    idx (_, _, v) = (v - 1) `mod` nBars
    bassSeq = bassNotes [ basses V.! idx s | s <- spans ]
    uppers  = upperParts [ (b, tones V.! idx s) | (b, s) <- zip bassSeq spans ]
    nextOf i xs = xs !! ((i + 1) `mod` length xs)
    scaleOf s = let i = idx s in if i < V.length scales then scales V.! i else tones V.! i

    bassLines = [ (v, zipWith (bassAt v) [0 ..] spans) | v <- noteValues ]

    -- the onsets inside a span: its start, then the bar's grid
    slots v (a, b, _) = let d = 4 / fromIntegral v
                            on = a : takeWhile (< b) [ fromIntegral k * d | k <- [floor (a / d) + 1 :: Int ..] ]
                        in zip on (drop 1 on ++ [b])
    bassAt v i s@(a, _, _) =
      let sl = slots v s
          -- into a rest the line has nowhere to lead: it keeps to its own bass
          toward = if joinedAfter i then nextOf i bassSeq else bassSeq !! i
          ps = walk (v >= 4) (scaleOf s) (tones V.! idx s) (bassSeq !! i) toward [ weight t | (t, _) <- drop 1 sl ]
      in [ Played t t' p 0 True (if t == a && t' - t >= 1 then "mor" else "") (scaleOf s) | ((t, t'), p) <- zip sl ps ]
    -- a downbeat wants a chord tone, the half-bar less so
    weight t | whole_ (t / 4) = 3
             | whole_ (t / 2) = 1
             | otherwise      = 0.2
    whole_ x = x == fromIntegral (floor x :: Int)

    strokesAt v i s@(a, b, _) us feet =
      [ Stroke { sOn = t, sOff = t', sStrong = t == a || whole_ (t / 4), sPlace = a, sBass = bs
               , sParts = zip us (order chord bs us)
               , sBefore = if t == a && joinedBefore i then uppers !! ((i - 1) `mod` length uppers) else []
               , sAfter = if t' == b && joinedAfter i then nextOf i uppers else []
               , sFoot = pMidi foot
               , sLeft = if t == a && joinedBefore i then let i' = (i - 1) `mod` length spans in close (bassSeq !! i') (tones V.! idx (spans !! i')) else []
               , sTones = chord, sScale = scaleOf s, sOctave = True }
      | ((t, t'), foot) <- zip (slots v s) feet ]
      where bs = bassSeq !! i
            chord = tones V.! idx s

    -- Whether a span follows straight on from the one before it, round the
    -- loop. A rest between two spans parts them: nothing is held over it,
    -- prepared across it or led into it.
    joinedBefore i =
      let (a, _, _)  = spans !! i
          (_, b', _) = spans !! ((i - 1) `mod` length spans)
      in b' == a || b' == a + period
    joinedAfter i = joinedBefore ((i + 1) `mod` length spans)

    -- the order in which the upper parts stay as the texture thins: the third
    -- of the chord, then the top part, then the rest
    order pcs b us =
      let isThird u = (u - b) `mod` 12 `elem` [3, 4] && u `mod` 12 `elem` pcs
          keep = sortOn (\j -> (not (isThird (us !! j)), negate j)) [0 .. length us - 1]
      in [ fromMaybe 3 (lookup j (zip keep [1 ..])) | j <- [0 .. length us - 1] ]
