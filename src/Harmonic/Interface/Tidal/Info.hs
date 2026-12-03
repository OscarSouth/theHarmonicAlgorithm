{-# LANGUAGE OverloadedStrings, ScopedTypeVariables #-}
-- |
-- Module      : Harmonic.Interface.Tidal.Info
-- Description : The four-line performer's panel, one bar at a time
--
-- The panel a player reads as each bar begins, printed into the
-- tidal-monitor window:
--
-- @
-- BAR 2  | ♩ 52 | kin 1.00 → | dyn 1.00 →
-- NOW    | D maj | D penta . A penta . D penta . // | D Ionian . D Lydian . D Ionian . //
-- NEXT   | E min | G penta                           | E Harm_Min
-- || grnd mp–p → ||
-- @
--
-- * BAR: the piece bar (read through the rehearsal transform, so it holds
--   under @runSyncFrom@ \/ @runSyncLoop@), the tempo, the form's kinetics
--   signal and dynamic envelope with their direction into the next bar, the
--   form bar when a kinetic form loops past its length, and the loop.
-- * NOW \/ NEXT: this bar's and the next bar's harmony as chord | pentatonic
--   (or a strata progression's tristrata and label) | mode. A column whose
--   content changes inside the bar is split into 2, 3 or 4 equal parts
--   divided by @.@, a part repeating the one before as @\/\/@; a change off
--   that grid reads @complex@, as does a set that names no chord, pentatonic
--   or mode, and the chromatic key reads @chromatic@.
-- * The sounding streams, each with the range of its written marks and its
--   loudness into the next bar.
--
-- A bar is four cycles, the convention every score and kinetic piece keeps.
-- A value fed by live input (a controller in the stream's state) has no
-- future: where the next bar's value changes with the controller state
-- removed, its arrow or NEXT row reads @·@.
module Harmonic.Interface.Tidal.Info
  ( infoLines
  , postPanel
  ) where

import Control.Exception (SomeException, try)
import Data.Aeson (encode, object, (.=))
import Data.List (dropWhileEnd, intercalate, nub, sortOn, transpose)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import Network.HTTP.Client
import Text.Printf (printf)
import Sound.Tidal.Context (Pattern(..), ControlPattern, ValueMap, Value(..), Time, ArcF(..), State(..), EventF(..), Context(..), pattern, queryArc)

import Harmonic.Interface.Tidal.Form (IK, Kinetics(..))
import Harmonic.Interface.Tidal.Score (dynTable, infoQuery, markOf)
import Harmonic.Interface.Tidal.Recall (renderProv)
import qualified Harmonic.Rules.Types.Harmony as H
import Harmonic.Rules.Types.Pitch (PitchClass(..), pitchClass)
import qualified Harmonic.Rules.Types.ProgressionContext as PC
import Harmonic.Rules.Types.Progression (Progression(..))
import qualified Harmonic.Rules.Types.Scale as Sc

-- | The panel for the bar that begins at cycle @c@: the IK, the global
-- transform (Tidal's @all@, where the rehearsal forms live), the loop being
-- rehearsed, the playing streams (muted ones already left out), the stream's
-- controller state, and the cycles per second.
infoLines :: IK -> (ControlPattern -> ControlPattern) -> Maybe (Time, Time)
          -> [(String, ControlPattern)] -> ValueMap -> Double -> Time -> [String]
infoLines k gf loop streams st cps c =
  [ barLine, row "NOW" nowCols, row "NEXT" nextCols, sectionLine ]
  where
    (kin, chordPat) = k
    here  = pieceTime gf c
    after = pieceTime gf (c + 4)

    -- BAR
    barLine = intercalate " | " $
      [ pad labelW (maybe "BAR —" (("BAR " ++) . show . barOf) here)
      , "♩ " ++ show (round (cps * 60) :: Int) ]
      ++ formBar
      ++ [ level "kin" (kSignal kin), level "dyn" (kDynamic kin) ]
      ++ [ "loop " ++ showBar a ++ "–" ++ showBar b | Just (a, b) <- [loop] ]
    formBar
      | Just t <- here, kLoopSecs kin > 0
      , let n = max 1 (round (kLoopSecs kin * kCps kin / 4)) :: Int
      , let fb = (barOf t - 1) `mod` n + 1
      , barOf t >= 1, fb /= barOf t = ["form " ++ show fb ++ "/" ++ show n]
      | otherwise = []
    level name sigP = case here of
      Nothing -> name ++ " —"
      Just t  -> name ++ " " ++ printf "%.2f" (fromMaybe 0 (at st sigP t)) ++ " " ++ arrow (trend sigP t)
    trend sigP t = do
      t' <- after
      now  <- at st sigP t
      next <- at st sigP t'
      if at Map.empty sigP t' /= Just next then Nothing else Just (next - now)

    -- NOW / NEXT
    nowCols  = maybe ["—"] (harmony st) here
    nextCols = case after of
      Nothing -> ["—"]
      Just t | harmony st t /= harmony Map.empty t -> ["·"]
             | otherwise -> harmony st t
    harmony ctl t
      | all (== "chromatic") cols = ["chromatic"]
      | otherwise = cols
      where
        samples = [ names ctl (t + 4 * fromIntegral i / 48) | i <- [0 .. 47 :: Int] ]
        cols = map grid (transpose samples)
    names ctl t = case (at ctl (kProg kin) t, at ctl chordPat t) of
      (Just pcx, Just w) -> let i = w - 1 in [ chordName pcx i, pentaName pcx i, modeName pcx i ]   -- selections count from 1, as in 'warp'
      _                  -> ["—", "—", "—"]
    row label cols = dropWhileEnd (== ' ') (intercalate " | " (pad labelW label : zipWith pad widths cols))
    widths | length nowCols == length nextCols = zipWith max (map length nowCols) (map length nextCols)
           | otherwise = map (const 0) nowCols ++ repeat 0
    labelW = 6

    -- the sounding streams
    sectionLine = case mapMaybe section (sortOn (scoreOrder . fst) streams) of
      [] -> "|| tacet ||"
      ss -> "|| " ++ intercalate " || " ss ++ " ||"
    section (name, pat) =
      let evs = sounding (gf pat) c
          nxt = sounding (gf pat) (c + 4)
      in if null evs then Nothing
         else Just (unwords (filter (not . null) [name, marks evs, arrow (loudness evs nxt)]))
    -- every note sounding in the bar, those held into it included
    sounding pat t = [ value e | e <- query pat (State (Arc t (t + 4)) (infoQuery st))
                               , any (`Map.member` value e) ["note", "n", "midinote"] ]
    marks evs = case sortOn rank (nub (mapMaybe markOf evs)) of
      []       -> ""
      [m]      -> m
      (m : ms) -> m ++ "–" ++ last ms
    rank m = fromMaybe 0 (lookup m dynTable)
    loudness evs nxt
      | null nxt  = Just (-1)
      | otherwise = Just (mean (amps nxt) / mean (amps evs) - 1)
    amps evs = [ a | v <- evs, Just (VF a) <- [Map.lookup "amp" v] ]
    mean xs = if null xs then 1 else sum xs / fromIntegral (length xs)

-- Streams in score order: the shared section names first, as a launcher
-- lists them, then any other stream by name.
scoreOrder :: String -> (Int, String)
scoreOrder name = (fromMaybe (length order) (lookup name (zip order [0 ..])), name)
  where order = ["preroll", "wind", "brss", "perc", "continuo", "solo", "moog", "strg", "tutti"]

-- The piece time Tidal queries a pattern at, at cycle @t@ under the global
-- transform; Nothing where the transform plays nothing (after
-- @runSyncBetween@'s last bar). A probe whose value is the time it is
-- queried at reads it through any transform.
pieceTime :: (ControlPattern -> ControlPattern) -> Time -> Maybe Time
pieceTime gf t = case queryArc (gf probe) (Arc t (t + eps)) of
  (e : _) | Just (VR v) <- Map.lookup "_t" (value e) -> Just v
  _ -> Nothing
  where
    probe = pattern $ \st -> [Event (Context []) Nothing (arc st) (Map.singleton "_t" (VR (start (arc st))))]

-- The value of a pattern at time @t@, queried with controls @ctl@.
at :: ValueMap -> Pattern a -> Time -> Maybe a
at ctl p t = value <$> listToMaybe (query p (State (Arc t (t + eps)) ctl))

eps :: Time
eps = 1 / 10000000

barOf :: Time -> Int
barOf t = floor (t / 4) + 1

showBar :: Time -> String
showBar b = if b == fromIntegral (floor b :: Int) then show (floor b :: Int) else show (fromRational b :: Double)

-- ↗ → ↘ for a relative change, · where the future is not known.
arrow :: Maybe Double -> String
arrow Nothing = "·"
arrow (Just d)
  | d >  0.04 = "↗"
  | d < -0.04 = "↘"
  | otherwise = "→"

pad :: Int -> String -> String
pad n s = s ++ replicate (n - length s) ' '

-- One column's 48 samples across the bar, as the coarsest split into 1, 2, 3
-- or 4 equal parts that holds every change, a part repeating its predecessor
-- written @//@.
grid :: [String] -> String
grid xs = case [ concatMap (take 1) ps | n <- [1, 2, 3, 4], let ps = chunks (48 `div` n) xs, all uniform ps ] of
  (p : _) -> intercalate " . " (ditto p)
  []      -> "complex"
  where
    uniform ys = all (== take 1 ys) (map pure ys)
    chunks n ys = if null ys then [] else take n ys : chunks n (drop n ys)
    ditto ys = zipWith (\prev y -> if Just y == prev then "//" else y) (Nothing : map Just ys) ys

-- The three layers' states at chord index @i@.
stateOf :: (PC.ProgressionContext -> Progression) -> PC.ProgressionContext -> Int -> Maybe H.CadenceState
stateOf layer pcx i = let sq = unProgression (layer pcx) in
  if Seq.null sq then Nothing else Just (Seq.index sq (i `mod` Seq.length sq))

pcsOf :: H.CadenceState -> [PitchClass]
pcsOf cs = nub [ iv + pitchClass (H.stateCadenceRoot cs) | iv <- H.cadenceIntervals (H.stateCadence cs) ]

chordName, pentaName, modeName :: PC.ProgressionContext -> Int -> String
chordName pcx i = case stateOf PC.triadLayer pcx i of
  Nothing -> "—"
  Just cs
    | length (pcsOf cs) == 12 -> "chromatic"
    | null (H.cadenceFunctionality (H.stateCadence cs)) -> "complex"
    | otherwise -> show (H.stateCadenceRoot cs) ++ " " ++ H.cadenceFunctionality (H.stateCadence cs)
pentaName pcx i = case (PC.pcProvenance pcx, stateOf PC.strataLayer pcx i) of
  (Just sq, _) | not (Seq.null sq) ->
    map (\ch -> if ch == ' ' then '·' else ch) (renderProv (Seq.index sq (i `mod` Seq.length sq)))
  (_, Nothing) -> "—"
  (_, Just cs)
    | length (pcsOf cs) == 12 -> "chromatic"
    | Just (Sc.Pentatonic fam r) <- Sc.pentaFromChroma (pcsOf cs) ->
        show (H.enharmonicFunc (H.stateSpelling cs) r) ++ " " ++ pentaWord fam
    | otherwise -> "complex"
  where
    pentaWord Sc.MajorPenta = "penta"
    pentaWord Sc.Okinawan   = "okinawan"
    pentaWord Sc.Iwato      = "iwato"
    pentaWord Sc.Kumoi      = "kumoi"
modeName pcx i = case stateOf PC.modeLayer pcx i of
  Nothing -> "—"
  Just cs
    | length (pcsOf cs) == 12 -> "chromatic"
    | Just m <- Sc.classifyModeAt (unPitchClass (pitchClass (H.stateCadenceRoot cs))) (pcsOf cs) ->
        show (H.stateCadenceRoot cs) ++ " " ++ Sc.showModeQuality (Sc.modeQuality m)
    | otherwise -> "complex"

-- | Repaint the tidal-monitor window with these lines: the listener on
-- 127.0.0.1:5000 clears its screen and prints them in place. False when no
-- listener answers within half a second.
postPanel :: [String] -> IO Bool
postPanel ls = do
  r <- try $ do
    mgr <- newManager defaultManagerSettings { managerResponseTimeout = responseTimeoutMicro 500000 }
    req <- parseRequest "http://127.0.0.1:5000/tidalcycles"
    let body = encode (object ["output" .= ("\ESC[H\ESC[2J" ++ intercalate "\n" ls), "panel" .= True])
    _ <- httpNoBody req { method = "POST", requestHeaders = [("Content-Type", "application/json")]
                        , requestBody = RequestBodyLBS body } mgr
    pure ()
  pure (either (\(_ :: SomeException) -> False) (const True) r)
