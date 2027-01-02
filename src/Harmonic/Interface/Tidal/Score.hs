-- |
-- Module      : Harmonic.Interface.Tidal.Score
-- Description : Score mode — bar blocks, degrees against the progression's layers, dynamic marks
--
-- The literal, linear way of writing for the orchestra: a piece is a list of
-- blocks addressed by bar number, each a stack of lines that read scale
-- degrees against a layer of the progression the form carries (T the chord,
-- S its pentatonic, M its mode), played by a primed instrument that takes its
-- dynamic as a mark. It is the counterpart of the kinetics workflow and shares
-- its slot: the progression in @k@ is a one-bar key from 'inKey', a generated
-- or recalled context, or anything else that feeds 'Harmonic.Interface.Tidal.Form.iK'.
--
-- @
-- key  = inKey D "major"                      -- one bar: D F# A | D E F# A B | D major
-- form = [rh 1 1 0.4 key, rh 9 1 0.8 key]     -- the dynamic arc, in score bars
--
-- wind f k d = p "wind" $ f $ score                 -- one section per family
--   [bars 3 9 $ flute' M "[1,2]" "p" k "[5 [2 4 . 5] [4 3 2 4 . 5] [4 5] ~!3]/28"
--   ] |* vel d
-- strg f k d = p "strg" $ f $ score
--   [bars 3 9 $ violin1' M 1 "mp" k "[12 [9 11 . 12] …]/28"
--   ] |* vel d
--
-- do let f = id; d = (* 1); k = iK tempo form (rep key 1)
--    runSync tempo                                    -- or runSyncLoop 3 9 tempo
--    mapM_ id [launch, setbpm tempo, display "" k, preroll 4 0.5, wind f k $ d 0.8, strg f k $ d 0.8]
-- @
--
-- Time is the session's: one cycle is one beat, four cycles a bar, bar 1 the
-- first bar of the piece at cycle 0. Bar 0 is the four cycles before it, the
-- pre-roll that BootTidal's @runSync@ opens the session on: silent, or a
-- pickup, or a @bars 0 0 $ bpm …@ count-in tempo. A block runs on its own clock ('seqP' starts each
-- pattern from its cycle 0 at the block's first beat), so an ostinato written
-- @\"[a b c]\/12\"@ starts on @a@ wherever the block is placed and a
-- @\"<~ x x>\"@ alternation counts its passes from the entry. What a line
-- reads from its context stays on the piece clock: a block at bar 17 hears
-- bar 17's chord, kinetics and dynamics.
--
-- 'fromBar', 'betweenBars' and 'loopBars' re-time a whole session so that a
-- chosen bar sounds at cycle 0, after the bar-0 pre-roll; BootTidal's
-- @runSyncFrom@, @runSyncBetween@ and @runSyncLoop@ install them over every
-- stream at once through Tidal's global transform.
module Harmonic.Interface.Tidal.Score (
    -- * Blocks
    bars, score,
    -- * The order the bars are played in
    assemble, assembleK,
    -- * Rehearsal
    fromBar, betweenBars, loopBars,
    -- * Sections of a linear piece
    staff, only,
    -- * The info panel's view of a line
    marked, infoQuery, markOf,
    -- * Pitch
    inKey, degrees,
    -- * Dynamics
    dyn, dynTable, ramp,
) where

import Data.Char (isSpace, toLower)
import Data.Foldable (toList)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Text.Read (readMaybe)
import Sound.Tidal.Context
import Harmonic.Interface.Tidal.Bridge (degreeLookup, closedPosition)
import Harmonic.Interface.Tidal.Form (Kinetics(..), IK, inBlock)
import qualified Harmonic.Rules.Types.Harmony as H
import Harmonic.Rules.Types.Pitch (NoteName, PitchClass(..), pitchClass, mkPitchClass)
import qualified Harmonic.Rules.Types.Progression as Pr
import qualified Harmonic.Rules.Types.ProgressionContext as PC
import Harmonic.Rules.Types.ProgressionContext (Layer)
import qualified Harmonic.Rules.Types.Scale as Sc

-- | A block of a score: bars @b1@ to @b2@ inclusive, four cycles per bar,
-- bar 1 at cycle 0 and bar 0 the four cycles before it, as a 'seqP' triple.
-- 'seqP' starts each block's pattern from its own cycle 0, so the same
-- mininotation reads the same at bar 1 and at bar 17. What the lines read
-- from their 'IK' stays on the piece clock ('Harmonic.Interface.Tidal.Form.pieceClock'):
-- a block at bar 17 hears bar 17's chord, kinetics and dynamics.
bars :: Time -> Time -> Pattern a -> (Time, Time, Pattern a)
bars b1 b2 p = (c, b2 * 4, inBlock (sam c) p)
  where c = (b1 - 1) * 4

-- | Sequence a list of blocks into one piece.
score :: [(Time, Time, Pattern a)] -> Pattern a
score = seqP

-- | The order the printed bars are played in, written as they are printed:
-- bar numbers as in 'bars' and the repeat signs between them, separated by
-- spaces.
--
-- @
-- order = "|: 1-8 :| |: 9-16 :|"            -- two repeated strains
-- order = "|: 1-6 [1. 7] :| [2. 8] 9-12"    -- first and second endings
-- piece k = assemble order $ score [...]
-- @
--
-- * @5@, @1-8@: a printed bar, a range of printed bars.
-- * @|:@ starts a repeat; @:|@ plays the bars since the last @|:@ again (with
--   no @|:@, since the last @:|@ or the start); @:|:@ is both.
-- * @[1. …]@ is a first ending, played on the first pass only; the @[2. …]@
--   after the @:|@ ends the second pass.
--
-- The repeated bars are the written score moved in time, so its lines read
-- the key, kinetics and dynamics of the printed bar, and the editor lights the
-- same literals on every pass. An event belongs to the pass its onset falls in
-- and keeps its full length. Bar 0 plays as written; after the last bar,
-- silence. Bar numbers outside the score ('fromBar', @runSyncFrom@, the info
-- panel) count the bars as played. An order with no bars (@""@) plays the
-- score as written. A token it cannot read is an error that names it.
assemble :: String -> Pattern a -> Pattern a
assemble order pat = assembleWith order (const pat)

-- Each run of an order plays @play@'s pattern for it, moved to where the run falls.
assembleWith :: String -> ((Time, Time, [(Int, Int)]) -> Pattern a) -> Pattern a
assembleWith order play
  | null runs = play (0, 0, [])
  | otherwise = stack (filterWhen (< 0) (play (0, 0, [])) : zipWith pass starts runs)
  where
    runs = runsOf order
    len (a, b, _) = (b - a + 1) * 4
    starts = scanl (+) 0 (map len runs)
    pass c r@(a, _, _) = filterWhen (\t -> t >= c && t < c + len r) (rotR (c - (a - 1) * 4) (play r))

-- | The same order for a context read outside the score: the launcher's
-- @display order k@ reads @k@ bar by bar as played, through @assembleK order
-- k@, to show the printed bar's key on every pass. The lines inside 'assemble'
-- read the plain @k@. With @""@ the context is as written.
--
-- It also carries where the order is, for the editor's cues: 'kBar' reads
-- the printed time, and 'kOrder' the words of the order in play.
assembleK :: String -> IK -> IK
assembleK order (kin, sel) =
  ( kin { kSignal  = assemble order (kSignal kin)
        , kDynamic = assemble order (kDynamic kin)
        , kProg    = assemble order (kProg kin)
        , kRow     = assemble order (kRow kin)
        , kBar     = assemble order (kBar kin)
        , kOrder   = assembleWith order (\(_, _, sps) -> pure sps) }
  , assemble order sel )

-- The printed bar ranges of an 'assemble' order, in the order they play, each
-- with the words of the order it lights while it plays, as (offset, length):
-- its own bar word, and on a pass that will be repeated the @:|@ that repeats
-- it. Reading left to right: @done@ has been played; @both@ holds the bars
-- since the last repeat sign, which both passes play; @v1@ the first ending.
runsOf :: String -> [(Time, Time, [(Int, Int)])]
runsOf order = go (tokens 0 order) [] [] [] False
  where
    go [] done both v1 _ = done ++ both ++ v1
    go ((t, sp) : ts) done both v1 first = case t of
      "|:"  -> go ts (done ++ both ++ v1) [] [] False
      ":|"  -> go ts (done ++ map (lit sp) (both ++ v1) ++ both) [] [] False
      ":|:" -> go ((":|", sp) : ("|:", sp) : ts) done both v1 first
      "["   -> case ts of
                 ("1.", _) : rest -> go rest done both v1 True
                 ("2.", _) : rest -> go rest done both v1 False
                 _                -> bad t
      "]"   -> go ts done both v1 False
      _     -> case barRange t of
                 Just (a, b) | first     -> go ts done both (v1 ++ [(a, b, [sp])]) first
                             -- a first ending runs up to its repeat sign: a
                             -- bar written after it would play before it
                             | not (null v1) -> stray t
                             | otherwise -> go ts done (both ++ [(a, b, [sp])]) v1 first
                 Nothing                 -> bad t
    lit sp (a, b, sps) = (a, b, sps ++ [sp])
    -- the words, brackets standing alone, each with its (offset, length)
    tokens _ [] = []
    tokens i cs@(c : rest)
      | isSpace c            = tokens (i + 1) rest
      | c == '[' || c == ']' = ([c], (i, 1)) : tokens (i + 1) rest
      | otherwise            = let w = takeWhile (\x -> not (isSpace x || x == '[' || x == ']')) cs
                                   len = length w
                               in (w, (i, len)) : tokens (i + len) (drop len cs)
    barRange t = case break (== '-') t of
      (a, "")      -> (\x -> (x, x)) <$> bar a
      (a, '-' : b) -> do { x <- bar a; y <- bar b; if x <= y then Just (x, y) else Nothing }
      _            -> Nothing
    bar w = case readMaybe w :: Maybe Int of
      Just b | b >= 1 -> Just (fromIntegral b)
      _               -> Nothing
    stray t = error ("assemble: " ++ show t ++ " follows the first ending in " ++ show order
                     ++ ": a first ending runs up to its :|, and what follows goes after it")
    bad t = error ("assemble: cannot read " ++ show t ++ " in " ++ show order
                   ++ ": write bars as 5 or 1-8, between |: :| :|: [1. …] [2. …]")

-- | The piece from bar @a@ on: bar @a@ sounds at cycle 0, and everything
-- before cycle 0 (bar 0: the count-in, the MIDI Start, a written pickup)
-- plays as written. An event that begins before bar @a@ is not heard; one
-- that begins inside it keeps its full length. Bars shift by whole cycles, so
-- a per-cycle pattern (the MIDI clock, a constant tempo) is unchanged.
fromBar :: Time -> Pattern a -> Pattern a
fromBar a = rehearse a id

-- | Bars @a@ to @b@ inclusive, once, after bar 0 as 'fromBar'; silence after
-- bar @b@, the MIDI clock included.
betweenBars :: Time -> Time -> Pattern a -> Pattern a
betweenBars a b = rehearse a (playFor 0 ((b - a + 1) * 4))

-- | Bars @a@ to @b@ inclusive, repeated, after bar 0 as 'fromBar'. Each pass
-- reads the same cycles of the piece, so a block's clock and the form's
-- dynamics restart with it.
loopBars :: Time -> Time -> Pattern a -> Pattern a
loopBars a b = rehearse a (timeLoop (pure ((b - a + 1) * 4)))

-- | Label a line, or a stack of lines, as belonging to section @name@: the
-- stream a launcher line plays it on. Orchestral instruments carry their
-- family already (@\"wind\"@, @\"brss\"@, @\"perc\"@, @\"strg\"@);
-- @staff@ moves one elsewhere (@staff \"solo\" $ violin1' …@) and places a
-- line that has no family (a synth, the drum kit, a piano @degrees@ line).
-- The outermost label wins. Outside a request from 'only' it is the
-- identity, so a kinetic piece is unaffected.
staff :: String -> ControlPattern -> ControlPattern
staff name p = p { query = q, pureValue = Nothing }
  where
    q st = case Map.lookup sectionKey (controls st) of
      Just (VS want)
        | want == name -> map (fmap (Map.insert staffKey (VS name)))
                              (query p st { controls = Map.delete sectionKey (controls st) })
        | otherwise    -> []
      _ -> query p st

-- | The lines of a linear piece that belong to section @name@: those its
-- 'staff' labels (or their instruments' families) place there. A line with
-- no label plays only under @\"tutti\"@, which is the whole piece.
only :: String -> ControlPattern -> ControlPattern
only "tutti" p = p
only name p = p { query = q, pureValue = Nothing }
  where
    q st = [ fmap (Map.delete staffKey) e
           | e <- query p st { controls = Map.insert sectionKey (VS name) (controls st) }
           , Just (VS lbl) <- [Map.lookup staffKey (value e)], lbl == name ]

-- | Under an 'infoQuery', stamp each event with its written dynamic mark,
-- sampled from @dy@ at the onset as the line's velocity is. Outside one it is
-- the identity, so nothing extra reaches the MIDI target.
marked :: Pattern String -> ControlPattern -> ControlPattern
marked dy p = p { query = q, pureValue = Nothing }
  where
    q st | Map.member infoKey (controls st) = query (p # pS markKey dy) st
         | otherwise                        = query p st

-- | Query controls that ask the lines for what the info panel shows (their
-- written marks), on top of the stream's own controls.
infoQuery :: ValueMap -> ValueMap
infoQuery = Map.insert infoKey (VB True)

-- | The written mark an event carries under an 'infoQuery'.
markOf :: ValueMap -> Maybe String
markOf v = case Map.lookup markKey v of
  Just (VS m) -> Just m
  _           -> Nothing

infoKey, markKey :: String
infoKey = "_info"
markKey = "_mark"

-- The section 'only' asks for, carried down the query; the label 'staff'
-- stamps on its events while one is asked for.
sectionKey, staffKey :: String
sectionKey = "_section"
staffKey   = "_staff"

-- Bar 0 as written; from cycle 0, bar @a@ onward through @window@.
rehearse :: Time -> (Pattern a -> Pattern a) -> Pattern a -> Pattern a
rehearse a window pat =
  stack [filterWhen (< 0) pat, filterWhen (>= 0) (window (rotL ((a - 1) * 4) pat))]

-- | A one-bar progression context for a key: the tonic triad on T (the
-- mode's degrees 1 3 5, so a minor key gives a minor triad and Lydian a
-- major one), the key's pentatonic on S (its parent major key's, rooted on
-- the tonic where the tonic belongs to it — A minor gives A C D E G — and
-- the mode's degrees 1 2 3 5 6 for the melodic and harmonic families) and
-- the mode itself on M. It feeds 'Harmonic.Interface.Tidal.Form.iK' like any
-- generated or recalled context, and round-trips through
-- 'Harmonic.Interface.Tidal.Recall.save'.
--
-- Names, case-insensitive: @major@ \/ @ionian@, @minor@ \/ @aeolian@,
-- @dorian@, @phrygian@, @lydian@, @mixolydian@, @locrian@, @melodic minor@,
-- @harmonic minor@, @harmonic major@, any 'Sc.ModeQuality' constructor
-- (@LydDom@, @AltDom@ …) or the name the panel prints for one (@Lyd_Dom@,
-- @Harm_Min@), and @chromatic@ (all twelve on every layer, so a degree is a
-- semitone). An unknown name is an error, raised as soon as the context
-- itself is asked for, before any of its layers: a typo must not become a
-- silent scale. A pentatonic rooted off the tonic is named in the key's own
-- spelling (A♭ Lydian's on E♭, not D♯).
inKey :: NoteName -> String -> PC.ProgressionContext
inKey tonic nm = sRoot `seq` PC.ProgressionContext (one tonic triad) (one sRoot penta) (one tonic mode) Nothing PC.FTriad
  where
    one root ivs = Pr.singleton (H.mkCadenceStatePCs root H.Unison ivs)
    r = unPitchClass (pitchClass tonic)
    (triad, penta, mode, sRoot) = case modeByName nm of
      Nothing | map toLower nm == "chromatic" -> ([0 .. 11], [0 .. 11], [0 .. 11], tonic)
              | otherwise -> error ("inKey: unknown mode " ++ show nm)
      Just q ->
        let ivs = sort [ (unPitchClass pc - r) `mod` 12 | pc <- Sc.modeChroma (Sc.Mode q (P r)) ]
            (parentPC, fam) = Sc.parentKey (Sc.Mode q (P r))
            parentPenta = map unPitchClass (Sc.pentaChroma (Sc.Pentatonic Sc.MajorPenta parentPC))
            (pentaRootPC, pentaIvs)
              | fam == Sc.Major && r `elem` parentPenta = (r, sort [ (p - r) `mod` 12 | p <- parentPenta ])
              | fam == Sc.Major = (unPitchClass parentPC, sort [ (p - unPitchClass parentPC) `mod` 12 | p <- parentPenta ])
              | otherwise = (r, map (ivs !!) [0, 1, 2, 4, 5])
            spelling = H.stateSpelling (H.mkCadenceStatePCs tonic H.Unison ivs)
            sName | pentaRootPC == r = tonic
                  | otherwise = H.enharmonicFunc spelling (mkPitchClass pentaRootPC)
        in (map (ivs !!) [0, 2, 4], pentaIvs, ivs, sName)

modeByName :: String -> Maybe Sc.ModeQuality
modeByName nm = case map toLower nm of
  "major"          -> Just Sc.Ionian
  "ionian"         -> Just Sc.Ionian
  "minor"          -> Just Sc.Aeolian
  "aeolian"        -> Just Sc.Aeolian
  "dorian"         -> Just Sc.Dorian
  "phrygian"       -> Just Sc.Phrygian
  "lydian"         -> Just Sc.Lydian
  "mixolydian"     -> Just Sc.Mixolydian
  "locrian"        -> Just Sc.Locrian
  "melodic minor"  -> Just Sc.MelMin
  "harmonic minor" -> Just Sc.HarmMin
  "harmonic major" -> Just Sc.HarmMaj
  low              -> lookup low [ (map toLower name, q) | q <- [minBound .. maxBound]
                                                       , name <- [show q, Sc.showModeQuality q] ]

-- | Scale degrees against a layer of the progression in @k@, at an octave.
-- Each degree reads the chord selected at its onset (the same rule as
-- 'Harmonic.Interface.Tidal.Bridge.arrange'); degree 0 is that bar's root at
-- the lattice's bass register (the root in [-12,-1]) and @n@ indexes the bar's
-- closed position above it, wrapping by octave — on a one-bar D major context
-- the M layer gives 0 → D3, 7 → D4, −7 → D2. The octave pattern shifts the
-- result by twelves and may carry a chord (@\"[1,2]\"@ sounds both octaves,
-- @\"[[1] [~]]\/16\"@ drops the notes under its rest).
degrees :: Layer -> Pattern Int -> IK -> Pattern Int -> Pattern Note
degrees lyr octv (kin, chordPat) degs =
  let scalesOf ctx =
        let sc = map (map fromIntegral . closedPosition) (toList (Pr.unProgression (PC.layer lyr ctx)))
        in (sc, length sc)
      cache = [ (ctx, scalesOf ctx) | ctx <- kProgs kin ]
      lookupCache ctx = maybe (scalesOf ctx) id (lookup ctx cache)
      pitches = innerJoin $ fmap (\ctx -> degreeLookup (lookupCache ctx) chordPat degs) (kProg kin)
  in pitches |+ fmap (fromIntegral . (* 12)) octv

-- | Dynamic marks as amplitude, 'dynTable' looked up per event. A mark the
-- table does not know yields no event, so under @#@ the note it would have
-- carried is dropped: a misspelt mark is heard as a missing note.
dyn :: Pattern String -> Pattern Double
dyn = filterJust . fmap (`lookup` dynTable)

-- | The amplitude of each dynamic mark, @ffff@ down to @pppp@.
dynTable :: [(String, Double)]
dynTable =
  [ ("ffff", 1.00), ("fff", 0.90), ("ff", 0.75), ("f", 0.65), ("mf", 0.55)
  , ("mp", 0.45), ("p", 0.40), ("pp", 0.35), ("ppp", 0.30), ("pppp", 0.25) ]

-- | A straight line from @lo@ to @hi@ across one cycle in 64 steps; @slow n@
-- stretches it over @n@ cycles. Multiply a line by it (@|* vel (slow 8 $
-- ramp 0.9 1.3)@) for a crescendo over two bars; the form's dynamic nodes do
-- the same for the whole arc.
ramp :: Pattern Double -> Pattern Double -> Pattern Double
ramp lo hi = segment 64 (range lo hi saw)
