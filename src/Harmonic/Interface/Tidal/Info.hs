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
-- NOW    | D maj | D penta . A penta . D penta . \/\/ | D Ionian . D Lydian . D Ionian . \/\/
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
--
-- The same thread sends the editor its cues ('cuesAt', 'sendCues'): where the
-- piece is, for the ha-cues Pulsar package to light in the code. 'layersAt'
-- and 'kineticsAt' give it the harmony in play and where the kinetics stand,
-- for a controller that follows them.
module Harmonic.Interface.Tidal.Info
  ( infoLines
  , postPanel
  , monitorPort
  , Cues(..)
  , cuesAt
  , soundingStreams
  , sendCues
  , cueMessage
  , clearCues
  , followCues
  , layersAt
  , barAt
  , signalAt
  , kineticsAt
  ) where

import Control.Exception (SomeException, try)
import Data.Fixed (mod')
import Data.Aeson (encode, object, (.=))
import Data.List (dropWhileEnd, intercalate, nub, sortOn, transpose)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.HTTP.Client
import qualified Sound.Osc.Fd as Osc
import qualified Sound.Osc.Transport.Fd.Udp as Osc
import Text.Printf (printf)
import Sound.Tidal.Context (Pattern(..), ControlPattern, ValueMap, Value(..), Time, ArcF(..), State(..), EventF(..), Context(..), pattern, queryArc, wholeOrPart)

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
    -- the bar of the form's current pass, read from the form's exact length
    -- as 'kineticsAt' reads it, so a form that ends inside a bar keeps count
    formBar
      | Just t <- here, t >= 0, kLoopCycles kin > 0
      , let loopC = kLoopCycles kin
            n     = ceiling (loopC / 4) :: Int
            fb    = floor ((t `mod'` loopC) / 4) + 1 :: Int
      , fb /= barOf t = ["form " ++ show fb ++ "/" ++ show n]
      | otherwise = []
    level name sigP = case here of
      Nothing -> name ++ " —"
      Just t  -> name ++ " " ++ levelAt st sigP t after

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
      let evs = sounding st (gf pat) c
          nxt = sounding st (gf pat) (c + 4)
      in if null evs then Nothing
         else Just (unwords (filter (not . null) [name, marks evs, arrow (loudness evs nxt)]))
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

-- Every note sounding in the bar from cycle @t@, those held into it included.
sounding :: ValueMap -> ControlPattern -> Time -> [ValueMap]
sounding st pat t = [ value e | e <- query pat (State (Arc t (t + 4)) (infoQuery st))
                              , any (`Map.member` value e) ["note", "n", "midinote"] ]

-- | The streams with a note in the bar from cycle @c@, in score order.
soundingStreams :: (ControlPattern -> ControlPattern) -> ValueMap -> [(String, ControlPattern)] -> Time -> [String]
soundingStreams gf st streams c =
  [ name | (name, pat) <- sortOn (scoreOrder . fst) streams, not (null (sounding st (gf pat) c)) ]

-- A level at piece time @t@ with its direction into @after@, the piece time
-- a bar on.
levelAt :: ValueMap -> Pattern Double -> Time -> Maybe Time -> String
levelAt st sigP t after = printf "%.2f" (fromMaybe 0 (at st sigP t)) ++ " " ++ arrow trend
  where
    trend = do
      t'   <- after
      now  <- at st sigP t
      next <- at st sigP t'
      if at Map.empty sigP t' /= Just next then Nothing else Just (next - now)

-- Streams in score order: the shared section names first, as a launcher
-- lists them, then any other stream by name.
scoreOrder :: String -> (Int, String)
scoreOrder name = (fromMaybe (length order) (lookup name (zip order [0 ..])), name)
  where order = ["preroll", "wind", "brss", "perc", "ctuo", "continuo", "solo", "moog", "strg", "tutti"]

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
    -- named on the root its family measures from: an inverted triad on
    -- its root (C maj_1stInv over E), a jazz bar on its bass
    | otherwise -> show (H.enharmonicFunc (H.stateSpelling cs) (H.frameRoot (PC.movementFrame pcx) cs))
                     ++ " " ++ H.cadenceFunctionality (H.stateCadence cs)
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

-- | Where the piece is, as the editor lights it in the code.
data Cues = Cues
  { cueBar      :: Int          -- ^ the printed bar ('kBar'); -1 outside the piece
  , cueRow      :: Int          -- ^ the form row in play ('kRow'), counted from 0 as written
  , cueLabel    :: String       -- ^ the row's progress: its bar, and the kinetics and dynamic
                                --   levels; empty for a one-row form
  , cueState    :: Int          -- ^ the chord or key state selected, counted from 0; -1 for none
  , cueWarp     :: [Int]        -- ^ the columns, counted from 1, of the selection literal's
                                --   words in play
  , cueOrder    :: [(Int, Int)] -- ^ the words of the @assemble@ order in play ('kOrder')
  , cueSections :: [String]     -- ^ the sounding streams
  } deriving (Eq, Show)

-- | The cues at cycle @now@: the IK, the global transform and the stream's
-- controller state, as 'infoLines' takes them, and the sounding streams.
cuesAt :: IK -> (ControlPattern -> ControlPattern) -> ValueMap -> [String] -> Time -> Cues
cuesAt (kin, chordPat) gf st sections now = case pieceTime gf now of
  Nothing -> Cues (-1) (-1) "" (-1) [] [] sections
  Just t  -> Cues
    { cueBar      = maybe (-1) barOf (at st (kBar kin) t)
    , cueRow      = maybe (-1) value rowEv
    , cueLabel    = label t
    , cueState    = maybe (-1) (subtract 1) (at st chordPat t)   -- selections count from 1, as in 'warp'
    , cueWarp     = [ x | e <- evAt chordPat t, ((x, 1), _) <- contextPosition (context e) ]
    , cueOrder    = fromMaybe [] (at st (kOrder kin) t)
    , cueSections = sections
    }
    where
      rowEv = if t < 0 then Nothing else listToMaybe (evAt (kRow kin) t)   -- bar 0 is before the form
  where
    evAt p t = query p (State (Arc t (t + eps)) st)
    label t
      | kLoopSecs kin <= 0 || t < 0 = ""
      | Just e <- listToMaybe (evAt (kRow kin) t) =
          let Arc a b = wholeOrPart e
              after   = pieceTime gf (now + 4)
          in "bar " ++ show (floor ((t - a) / 4) + 1 :: Int) ++ "/" ++ show (ceiling ((b - a) / 4) :: Int)
             ++ " · kin " ++ levelAt st (kSignal kin) t after
             ++ " · dyn " ++ levelAt st (kDynamic kin) t after
      | otherwise = ""

-- | The chord, pentatonic (or tristrata) and mode states selected at cycle
-- @now@, each Nothing where its layer is empty; Nothing outside the piece.
layersAt :: IK -> (ControlPattern -> ControlPattern) -> ValueMap -> Time
         -> Maybe (Maybe H.CadenceState, Maybe H.CadenceState, Maybe H.CadenceState)
layersAt k gf st now = do
  (pcx, i) <- barAt k gf st now
  pure (stateOf PC.triadLayer pcx i, stateOf PC.strataLayer pcx i, stateOf PC.modeLayer pcx i)

-- | The context in force at cycle @now@ and the bar of it selected, counted
-- from 0; Nothing outside the piece.
barAt :: IK -> (ControlPattern -> ControlPattern) -> ValueMap -> Time -> Maybe (PC.ProgressionContext, Int)
barAt (kin, chordPat) gf st now = do
  t   <- pieceTime gf now
  pcx <- at st (kProg kin) t
  w   <- at st chordPat t
  pure (pcx, w - 1)   -- selections count from 1, as in 'warp'

-- | The kinetics level at cycle @now@, read with the stream's controller
-- state: what a line's band is held against.
signalAt :: IK -> (ControlPattern -> ControlPattern) -> ValueMap -> Time -> Maybe Double
signalAt (kin, _) gf st now = pieceTime gf now >>= at st (kSignal kin)

-- | Where the kinetics stand at cycle @now@. A form with a length is read as
-- its position, 0 at the start and 1 at the end ('Left'); a form with none (a
-- single node, or live kinetics) as the kinetics level itself ('Right'), read
-- with the stream's controller state so it follows a control that feeds it.
kineticsAt :: IK -> (ControlPattern -> ControlPattern) -> ValueMap -> Time -> Maybe (Either Double Double)
kineticsAt (kin, _) gf st now = do
  t <- pieceTime gf now
  let loopC = kLoopCycles kin
  if loopC > 0
    then pure (Left (if t < 0 then 0 else fromRational ((t `mod'` loopC) / loopC)))
    else Right <$> at st (kSignal kin) t

-- | Send the cues to the ha-cues package, on UDP 6014 as one @/ha/cues@
-- message. Nothing listening is not an error.
sendCues :: Cues -> IO ()
sendCues = sendCueMessage . cueMessage

-- | The cues as the @/ha\/cues@ message the ha-cues package reads. Its
-- strings are UTF-8, which is how the package decodes them: the label
-- carries @·@ and the arrows, and a section may be named in any script.
-- The OSC library's own string keeps one byte of each character.
cueMessage :: Cues -> Osc.Message
cueMessage c = Osc.message "/ha/cues"
  [ Osc.int32 (cueBar c), Osc.int32 (cueRow c), utf8 (cueLabel c), Osc.int32 (cueState c)
  , utf8 (unwords (map show (cueWarp c)))
  , utf8 (unwords [ show o ++ ":" ++ show l | (o, l) <- cueOrder c ])
  , utf8 (unwords (cueSections c)) ]
  where utf8 = Osc.AsciiString . TE.encodeUtf8 . T.pack

-- | Clear every cue the ha-cues package shows.
clearCues :: IO ()
clearCues = sendCueMessage (Osc.message "/ha/clear" [])

-- | Have the editor's score and surface panes keep to the line in play
-- ('True') or leave them where the reader puts them ('False'): one
-- @/ha\/follow@ message to the ha-cues package.
followCues :: Bool -> IO ()
followCues on = sendCueMessage (Osc.message "/ha/follow" [Osc.int32 (if on then 1 else 0 :: Int)])

sendCueMessage :: Osc.Message -> IO ()
sendCueMessage m = do
  r <- try (Osc.withTransport (Osc.openUdp "127.0.0.1" 6014) (\u -> Osc.sendMessage u m))
  either (\(_ :: SomeException) -> pure ()) pure r

-- | The tidal-monitor's port, as @scripts\/tidal-monitor\/listener.py@ binds it.
monitorPort :: Int
monitorPort = 5151

-- | Repaint the tidal-monitor window with these lines: the listener on
-- 127.0.0.1 at 'monitorPort' clears its screen and prints them in place.
-- False when no listener takes them within half a second: none answers,
-- or what answers on the port is some other server and refuses the post.
postPanel :: [String] -> IO Bool
postPanel ls = do
  r <- try $ do
    mgr <- newManager defaultManagerSettings { managerResponseTimeout = responseTimeoutMicro 500000 }
    req <- parseUrlThrow ("http://127.0.0.1:" ++ show monitorPort ++ "/tidalcycles")
    let body = encode (object ["output" .= ("\ESC[H\ESC[2J" ++ intercalate "\n" ls), "panel" .= True])
    _ <- httpNoBody req { method = "POST", requestHeaders = [("Content-Type", "application/json")]
                        , requestBody = RequestBodyLBS body } mgr
    pure ()
  pure (either (\(_ :: SomeException) -> False) (const True) r)
