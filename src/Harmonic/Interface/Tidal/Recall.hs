-- |
-- Module      : Harmonic.Interface.Tidal.Recall
-- Description : Progressions as paste-able text (save \/ recall)
--
-- A generated 'PC.ProgressionContext' lives only as long as the GHCi
-- session that bound it. 'save' prints it as a chart, one bar per line,
-- shaped as a complete @name = recall …@ statement. Paste that into the
-- live file and evaluating it binds the identical context in any later
-- session.
--
-- A chart writes what cannot be worked out and nothing else. A bar is its
-- notes, root first. Its name is the one its notes take, its movement the
-- motion from the bar before, its spelling the one its notes show; each is
-- written only where the stored one is another. A bar that is the bar
-- before again is @%@. The scale layers are left out where they follow
-- from the chords (the chordscale analysis of a
-- 'Harmonic.Framework.Builder.gen' or 'Harmonic.Framework.Builder.genJ'
-- progression, the walk of a strata one) and written beside the chords,
-- @T | S | M@, where they do not, with @=@ for a layer that is the bar's
-- chord. A strata chart ends each bar with its place in the walk. 'save'
-- reads its own text back before printing it and writes a fuller form
-- wherever a shorter one would not return the same context, so the text is
-- exact for every family.
--
-- 'recall' is pure, so the pasted binding can be re-evaluated at will, and
-- the same rules make a chart easy to write by hand:
-- @recall "triad" ["C E G", "%", "F A C", "G B D"]@.
module Harmonic.Interface.Tidal.Recall
  ( save
  , recall
  , recallE
  , renderChart
  , renderState
  , renderProv
  , parseState
  , familyWord
  ) where

import Control.Monad (foldM)
import Data.Char (toLower)
import Data.Foldable (toList)
import Data.List (intercalate, transpose, dropWhileEnd, isPrefixOf, isSuffixOf, nub, sort)
import Data.List.Split (splitOn)
import qualified Data.Sequence as Seq
import qualified Data.Text as T
import Data.Time (getZonedTime, formatTime, defaultTimeLocale)
import Text.Read (readMaybe)

import Harmonic.Rules.Types.Pitch (NoteName, PitchClass(..), pitchClass, mkPitchClass, unPitchClass)
import qualified Harmonic.Rules.Types.Harmony as H
import qualified Harmonic.Rules.Types.Progression as Prog
import qualified Harmonic.Rules.Types.ProgressionContext as PC
import qualified Harmonic.Rules.Types.Scale as Sc
import qualified Harmonic.Rules.Import.Jazz as J
import Harmonic.Evaluation.Analysis.KeyArea (chordscale)
import Harmonic.Framework.Builder.Strata (strataLayers)

-------------------------------------------------------------------------------
-- State  <->  "notes… [name] [(movement)] [flat|sharp]"  or  "%"
-------------------------------------------------------------------------------

-- What a chart need not write for a state, given where the state stands.
data Place = Place
  { plNamer  :: [PitchClass] -> String   -- ^ the name its notes take
  , plBefore :: Maybe H.CadenceState     -- ^ the state of the bar before, in the same column
  , plChord  :: Maybe H.CadenceState     -- ^ the bar's chord, beside a scale layer
  , plMoves  :: Bool                     -- ^ a chord arriving by a motion (or a scale laid over the bar, which arrives by none)
  , plFrame  :: H.MovementFrame          -- ^ where that motion is measured: root to root, or bass to bass
  }

-- A state on its own: the corpus name, and no motion.
alone :: Place
alone = Place H.corpusFunctionality Nothing Nothing False H.RootMotion

-- |Render one state in full. Notes come root first; the remaining intervals
-- are spelled with the stored enharmonic function. The spelling word is
-- appended only when parsing the bare text would recover a different
-- spelling (an all-natural chord whose stored spelling is the non-default
-- one), so the common case stays a plain lead sheet.
renderState :: H.CadenceState -> String
renderState cs = unwords (notes ++ [name, move] ++ mark)
  where
    (notes, name, move, word) = parts cs
    mark | parseState (unwords (notes ++ [name, move])) == Right cs = []
         | otherwise = [word]

-- The four things a state's text is made of.
parts :: H.CadenceState -> ([String], String, String, String)
parts cs = (notes, name, "(" ++ show (H.cadenceMovement cad) ++ ")", spellingWord (H.stateSpelling cs))
  where
    root   = H.stateCadenceRoot cs
    rootPC = pitchClass root
    spell  = H.enharmonicFunc (H.stateSpelling cs)
    cad    = H.stateCadence cs
    ivs    = case H.cadenceIntervals cad of
               (P 0 : rest) -> rest
               other        -> other
    notes  = show root : [ show (spell (i + rootPC)) | i <- ivs ]
    name   = case H.cadenceFunctionality cad of
               "" -> "-"
               n  -> n

-- The shortest text that reads back as the state where it stands: the bar
-- before again, the bar's chord again, or its notes with as little after
-- them as will do.
renderStateIn :: Place -> H.CadenceState -> String
renderStateIn place cs =
  case [ txt | txt <- "%" : "=" : written, parseStateIn place txt == Right cs ] of
    (txt : _) -> txt
    []        -> renderState cs
  where
    (notes, name, move, word) = parts cs
    written = [ unwords (notes ++ n ++ m ++ w) | w <- [[], [word]], n <- [[], [name]], m <- [[], [move]] ]

spellingWord :: H.EnharmonicSpelling -> String
spellingWord H.FlatSpelling  = "flat"
spellingWord H.SharpSpelling = "sharp"

-- |Parse one state standing alone. Grammar: one or more note names (first =
-- root), then in any order an optional chord name (@-@ for an empty name;
-- absent → the corpus namer), an optional @(movement)@ in @show@ form or
-- the integer form of @lead'@ (absent → pedal), and an optional @flat@ \/
-- @sharp@.
parseState :: String -> Either String H.CadenceState
parseState = parseStateIn alone

-- A state where it stands in a chart. @%@ is the state of the bar before
-- again, arriving by no motion, and @=@ in a scale column is the bar's
-- chord as it stands. A name not written is the one the notes take there,
-- and a movement not written is the motion from the bar before (none for
-- the first bar, and none for a scale laid over a bar).
parseStateIn :: Place -> String -> Either String H.CadenceState
parseStateIn place s
  | words s == ["%"] = case plBefore place of
      Just b  -> Right b { H.stateCadence = (H.stateCadence b) { H.cadenceMovement = H.Unison } }
      Nothing -> Left "% has no bar before it"
  | words s == ["="] = maybe (Left "= stands in the S and M columns, for the bar's chord") Right (plChord place)
  | length (filter (== '(') s) /= length (filter (== ')') s) = Left ("unclosed bracket in " ++ show s)
  | otherwise = case span isNoteTok (tokens s) of
      ([], _)                    -> Left ("no notes in " ++ show s)
      (rootTok : tailToks, rest) -> do
        let root   = noteFromTok rootTok
            rootPC = pitchClass root
            -- Zero form whatever order the notes were typed in, each once:
            -- inversion tests and the literal voicing read the stored order.
            ivs    = P 0 : sort (nub (filter (/= P 0)
                       [ pitchClass (noteFromTok tok) - rootPC | tok <- tailToks ]))
        (mName, mMove, mSpell) <- classify rest (Nothing, Nothing, Nothing)
        let name = case mName of
                     Nothing  -> plNamer place ivs
                     Just "-" -> ""
                     Just n   -> n
            abs' = [ unPitchClass (i + rootPC) | i <- ivs ]
            lowered = map (map toLower) tailToks
            spelling = case mSpell of
              Just sp -> sp
              Nothing -> case H.noteNameImpliesSpelling root of
                Just sp -> sp
                Nothing
                  | any (\tok -> 'b' `elem` drop 1 tok) lowered -> H.FlatSpelling
                  | any ('#' `elem`) lowered                    -> H.SharpSpelling
                  | otherwise                                    -> H.inferSpelling abs'
            still = H.CadenceState (H.Cadence name H.Unison ivs) root spelling
            move = case (mMove, plBefore place) of
                     (Just mv, _)                       -> mv
                     (Nothing, Just b) | plMoves place  -> H.movementBetween (plFrame place) b still
                     _                                  -> H.Unison
        pure (H.CadenceState (H.Cadence name move ivs) root spelling)
  where
    -- words, except that one parenthesised group ("(asc 5)") stays whole
    tokens str = case break (== '(') str of
      (before, '(' : rest) | (inner, ')' : after) <- break (== ')') rest
        -> words before ++ ["(" ++ inner ++ ")"] ++ words after
      _ -> words str

    classify [] acc = Right acc
    classify (tok : toks) (n, m, sp)
      | Just sp' <- spellingFromWord tok =
          if sp == Nothing then classify toks (n, m, Just sp') else Left ("two spellings in " ++ show s)
      | "(" `isPrefixOf` tok && ")" `isSuffixOf` tok = do
          mv <- parseMoveTok (init (drop 1 tok))
          if m == Nothing then classify toks (n, Just mv, sp) else Left ("two movements in " ++ show s)
      | otherwise =
          if n == Nothing then classify toks (Just tok, m, sp) else Left ("two chord names in " ++ show s)

    spellingFromWord tok = case map toLower tok of
      "flat"  -> Just H.FlatSpelling
      "sharp" -> Just H.SharpSpelling
      _       -> Nothing

    parseMoveTok inner
      | Just n <- readMaybe inner :: Maybe Int = Right (H.toMovement (P 0) (mkPitchClass n))
      | inner == "empty" = Right H.Empty
      | otherwise = case read inner :: H.Movement of
          H.Empty -> Left ("unknown movement " ++ show inner)
          mv      -> Right mv

-- The seventeen note names, matched case-insensitively on their @show@ form.
noteTable :: [(String, NoteName)]
noteTable = [ (map toLower (show n), n) | n <- [minBound .. maxBound] ]

isNoteTok :: String -> Bool
isNoteTok t = map toLower t `elem` map fst noteTable

noteFromTok :: String -> NoteName
noteFromTok t = maybe (error ("not a note name: " ++ t)) id (lookup (map toLower t) noteTable)

-------------------------------------------------------------------------------
-- Context  <->  chart lines
-------------------------------------------------------------------------------

-- |The family keyword 'save' prints and 'recall' expects.
familyWord :: PC.Family -> String
familyWord PC.FTriad    = "triad"
familyWord PC.FExtended = "extended"
familyWord PC.FStrata   = "strata"
familyWord PC.FJazz     = "jazz"
familyWord PC.FPoly     = "poly"

familyFromWord :: String -> Either String PC.Family
familyFromWord w =
  case [ f | f <- [minBound .. maxBound], familyWord f == map toLower w ] of
    (f : _) -> Right f
    []      -> Left ("unknown family " ++ show w ++ "; one of triad extended strata jazz poly")

-- The places of the three columns of a chart of a family, after the bar
-- before. T is a chord arriving by a motion; S and M are chords of their
-- own in a polytonal progression and scales over the bar in every other.
-- A jazz chord takes the name the jazz namer gives its notes.
placesOf :: PC.Family -> Maybe (H.CadenceState, H.CadenceState, H.CadenceState) -> Maybe H.CadenceState -> (Place, Place, Place)
placesOf fam before chord =
  ( Place tName (pick (\(x, _, _) -> x)) Nothing True  frame
  , Place H.corpusFunctionality (pick (\(_, x, _) -> x)) chord chains frame
  , Place H.corpusFunctionality (pick (\(_, _, x) -> x)) chord chains frame )
  where
    pick f = f <$> before
    chains = fam == PC.FPoly
    frame  = if fam == PC.FJazz then H.BassMotion else H.RootMotion
    tName ivs
      | fam == PC.FJazz = maybe (H.corpusFunctionality ivs) T.unpack (J.jazzFunctionality (map unPitchClass ivs))
      | otherwise       = H.corpusFunctionality ivs

-- |The lines of a context's chart, one per bar, in the shortest of its
-- forms that reads back as the same context: @T@ where the scale layers
-- follow from the chords, @T | provenance@ for a strata walk whose layers
-- follow from it, and @T | S | M@ with or without the provenance column
-- where they do not; a layer that is the bar's chord is @=@. A bar that is
-- the bar before again in every column is @%@ alone. Columns are padded so
-- the separators line up.
renderChart :: PC.ProgressionContext -> [String]
renderChart pc =
  case [ ls | ls <- map (renderAs pc) forms, recallE (familyWord (PC.pcFamily pc)) ls == Right pc ] of
    (ls : _) -> ls
    []       -> renderAs pc True
  where forms = [False, True]

-- The chart with its scale layers written, or left to be worked out.
renderAs :: PC.ProgressionContext -> Bool -> [String]
renderAs pc layers = map (dropWhileEnd (== ' ') . join) rows
  where
    fam    = PC.pcFamily pc
    states l = toList (Prog.unProgression (l pc))
    bars   = zip3 (states PC.triadLayer) (states PC.strataLayer) (states PC.modeLayer)
    provs  = maybe [] toList (PC.pcProvenance pc)
    cells before (t, s, m) =
      let (pT, pS, pM) = placesOf fam before (Just t)
      in renderStateIn pT t : (if layers then [renderStateIn pS s, renderStateIn pM m] else [])
    stateCols = zipWith cells (Nothing : map Just bars) bars
    provCol   = [ if Just p == before then "%" else renderProv p | (before, p) <- zip (Nothing : map Just provs) provs ]
    rows      = if null provs then stateCols else zipWith (\cs p -> cs ++ [p]) stateCols provCol
    widths    = map (maximum . (0 :) . map length) (transpose (filter (any (/= "%")) rows))
    join cs | all (== "%") cs = "%"
            | otherwise       = intercalate " | " (zipWith padTo widths cs)
    padTo n str = str ++ replicate (n - length str) ' '

-- |A bar's strata provenance as the chart writes it: the tristrata's three
-- strata joined by hyphens, then the bar's own (@II-VI-X VI@).
renderProv :: (Sc.Tristrata, Sc.StrataLabel) -> String
renderProv (t, s) =
  intercalate "-" (map show [Sc.ts1 t, Sc.ts2 t, Sc.ts3 t]) ++ " " ++ show s

parseProv :: String -> Either String (Sc.Tristrata, Sc.StrataLabel)
parseProv str = case words str of
  [tri, lab] | [Just a, Just b, Just c] <- map readMaybe (splitOn "-" tri)
             , Just l <- readMaybe lab
             -> if Sc.Tristrata a b c `notElem` Sc.validTristrata
                  then Left ("bad provenance " ++ show str ++ ": " ++ tri ++ " is not a tristrata")
                else if l `notElem` [a, b, c]
                  then Left ("bad provenance " ++ show str ++ ": " ++ lab ++ " is not a strata of " ++ tri)
                else Right (Sc.Tristrata a b c, l)
  _ -> Left ("bad provenance " ++ show str ++ "; expected e.g. I-V-X V")

-- One bar as it is read: its three states (S and M only where the chart
-- writes them) and its place in a strata walk.
type Bar = (H.CadenceState, Maybe (H.CadenceState, H.CadenceState), Maybe (Sc.Tristrata, Sc.StrataLabel))

-- |Rebuild a context from its family keyword and chart lines; the total
-- form of 'recall' for callers that want the error rather than a crash.
recallE :: String -> [String] -> Either String PC.ProgressionContext
recallE famWord ls = do
  fam <- familyFromWord famWord
  let rows = [ (i, map trim (splitOn "|" l)) | (i, l) <- zip [1 :: Int ..] ls ]
  -- every bar is written in the one form; a bare % stands for a whole bar in any of them
  width <- case [ (i, length cs) | (i, cs) <- rows, cs /= ["%"] ] of
    [] | null rows -> Right 1
       | otherwise -> Left "bar 1: % has no bar before it"
    ((i0, n) : rest)
      | n > 4 -> Left ("bar " ++ show i0 ++ ": " ++ forms ++ ", got " ++ show n ++ " parts")
      | otherwise -> case [ (i, m) | (i, m) <- rest, m /= n ] of
          []           -> Right n
          ((i, m) : _) -> Left ("bar " ++ show i ++ ": " ++ show m ++ " parts where bar " ++ show i0 ++ " has "
                                 ++ show n ++ "; every bar takes the one form (" ++ forms ++ ")")
  bars <- reverse <$> foldM (bar fam width) [] rows
  let ts   = [ t | (t, _, _) <- bars ]
      tl   = Prog.fromCadenceStates ts
      prov = sequence [ p | (_, _, p) <- bars ]
      whole sl ml = PC.normalizeFamily (PC.ProgressionContext tl sl ml (Seq.fromList <$> (if null bars then Nothing else prov)) fam)
  case (sequence [ sm | (_, sm, _) <- bars ], prov) of
    -- the scale layers as written
    (Just sms, _) | not (null bars) ->
      Right (whole (Prog.fromCadenceStates (map fst sms)) (Prog.fromCadenceStates (map snd sms)))
    -- a strata walk fixes its layers
    (_, Just ps) | not (null bars) ->
      let (ss, ms) = strataLayers [ (s, t) | (t, s) <- ps ] ts
      in Right (whole (Prog.fromCadenceStates ss) (Prog.fromCadenceStates ms))
    -- the chords alone: the layers the chordscale analysis hears in them
    _ -> case whole tl tl of
      plain | PC.pcFamily plain == PC.FPoly && not (null bars)
                -> Left "a poly chart writes its three layers: T | S | M"
            | otherwise -> Right (chordscale plain)
  where
    forms = "T, T | provenance, T | S | M or T | S | M | provenance"
    trim = dropWhileEnd (== ' ') . dropWhile (== ' ')
    at i lbl = either (\e -> Left ("bar " ++ show i ++ ": " ++ lbl ++ e)) Right

    bar :: PC.Family -> Int -> [Bar] -> (Int, [String]) -> Either String [Bar]
    bar fam width done (i, cells0) = do
      let cells  = if cells0 == ["%"] then replicate width "%" else cells0
          before = case done of { (b : _) -> Just b; [] -> Nothing }
          layersBefore = before >>= \(t, sm, _) -> (\(s, m) -> (t, s, m)) <$> sm
          (pT0, pS0, pM0) = placesOf fam layersBefore Nothing
          pT' = pT0 { plBefore = (\(t, _, _) -> t) <$> before }
          provOf txt
            | fam /= PC.FStrata = Left ("bar " ++ show i ++ ": a provenance column belongs to a strata chart")
            | txt == "%" = maybe (Left ("bar " ++ show i ++ ": % has no bar before it")) Right (before >>= \(_, _, p) -> p)
            | otherwise  = at i "" (parseProv txt)
          state lbl place txt = at i lbl (parseStateIn place txt)
          layers t s m = (,) <$> state "S " pS0 { plChord = Just t } s <*> state "M " pM0 { plChord = Just t } m
      new <- case cells of
        [tx]             -> do { t <- state "T " pT' tx; pure (t, Nothing, Nothing) }
        [tx, px]         -> do { t <- state "T " pT' tx; p <- provOf px; pure (t, Nothing, Just p) }
        [tx, sx, mx]     -> do { t <- state "T " pT' tx; sm <- layers t sx mx; pure (t, Just sm, Nothing) }
        [tx, sx, mx, px] -> do { t <- state "T " pT' tx; sm <- layers t sx mx; p <- provOf px; pure (t, Just sm, Just p) }
        segs             -> Left ("bar " ++ show i ++ ": " ++ forms ++ ", got " ++ show (length segs) ++ " parts")
      pure (new : done)

-- |Bind a saved chart back to a context. The first argument is the family
-- keyword 'save' printed; each string is one bar. A bar is its chord, as
-- notes with the root first, or @%@ for the bar before again:
--
-- @
-- verse = recall "triad"
--   [ "D F A"
--   , "%"
--   , "A C E"
--   , "Bb D F"
--   ]
-- @
--
-- The name, the movement and the spelling may follow the notes
-- (@"A C E min (desc 5) flat"@) and are worked out where they do not: the
-- name the notes take, the motion from the bar before, the spelling the
-- notes show. The scale layers are the ones the chordscale analysis hears
-- in the chords; to write them, every bar is @T | S | M@. A strata chart
-- ends each bar with its place in the walk (@"A C# E | II-VI-X VI"@), from
-- which its layers follow. Malformed text raises an error naming the bar
-- and column when the context is first used, which in a running pattern
-- is on the clock; 'recallE' returns the error as a value, for a check at
-- the prompt before the chart is played.
recall :: String -> [String] -> PC.ProgressionContext
recall famWord = either error id . recallE famWord

-- |Print a context as a complete, paste-ready @name = recall …@ statement,
-- each bar with the chord's name beside it as the grid prints it:
--
-- @
-- save "verse" s
-- -- saved 2026-10-17 · 4 bars · triad
-- verse = recall "triad"
--   [ "D F A"    -- D min
--   , "%"
--   , "A C E"    -- A min
--   , "Bb D F"   -- Bb maj
--   ]
-- @
--
-- Copy the block into the live file; evaluating it next session binds
-- @verse@ equal to @s@ (every layer, name, movement, spelling and strata
-- provenance). The text is parsed back and compared before printing, so a
-- block that would not round-trip is reported instead of emitted.
save :: String -> PC.ProgressionContext -> IO ()
save name pc = do
  day <- formatTime defaultTimeLocale "%Y-%m-%d" <$> getZonedTime
  let fam    = familyWord (PC.pcFamily pc)
      ls     = renderChart pc
      quoted = map show ls
      width  = maximum (0 : map length quoted)
      chords = [ Prog.showHarmony (H.enharmonicFunc (H.stateSpelling cs)) cs
               | cs <- toList (Prog.unProgression (PC.triadLayer pc)) ]
      -- a bar that is the bar before again needs no name beside it
      line open l q chord
        | l == "%"  = open ++ q
        | otherwise = open ++ q ++ replicate (width - length q + 3) ' ' ++ "-- " ++ chord
      body   = case ls of
                 [] -> ["  []"]
                 _  -> zipWith4' line ("  [ " : repeat "  , ") ls quoted chords ++ ["  ]"]
      bars   = PC.pcLength pc
  case recallE fam ls of
    Right pc' | pc' == pc -> mapM_ putStrLn $
      ("-- saved " ++ day ++ " · " ++ show bars ++ (if bars == 1 then " bar · " else " bars · ") ++ fam)
      : (name ++ " = recall " ++ show fam)
      : body
    Right pc' -> putStrLn ("-- save: the chart does not read back the same (" ++ fault pc pc' ++ "); nothing emitted")
    Left err  -> putStrLn ("-- save: own output failed to parse (" ++ err ++ "); nothing emitted")
  where
    zipWith4' f (a : as) (b : bs) (c : cs) (d : ds) = f a b c d : zipWith4' f as bs cs ds
    zipWith4' _ _ _ _ _ = []
    -- What differs between a context and its chart read back: the first bar
    -- that does, or with every bar alike the family or the provenance.
    fault a b =
      let bars' x = zip3 (states (PC.triadLayer x)) (states (PC.strataLayer x)) (states (PC.modeLayer x))
          states  = toList . Prog.unProgression
          diffs   = [ i | (i, x, y) <- zip3 [1 :: Int ..] (bars' a) (bars' b), x /= y ]
      in case diffs of
           (i : _) -> "bar " ++ show i ++ " differs"
           [] | PC.pcLength a /= PC.pcLength b ->
                  show (PC.pcLength a) ++ " bars read back as " ++ show (PC.pcLength b)
              | PC.pcFamily a /= PC.pcFamily b ->
                  "its family is " ++ familyWord (PC.pcFamily a) ++ " and it reads back as "
                    ++ familyWord (PC.pcFamily b)
              | otherwise -> "its provenance differs"
