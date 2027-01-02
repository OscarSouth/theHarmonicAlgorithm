-- |
-- Module      : Harmonic.Framework.Builder.Portmanteau
-- Description : Portmanteau name generation from composer blend strings
--
-- Generates blended composer display names by extracting weighted
-- portions from beginning\/middle\/end of each composer name based
-- on their position and weight in the blend string.

module Harmonic.Framework.Builder.Portmanteau
  ( parseComposersWithOrder
  , makePortmanteau
  , extractByPosition
  , takeFromBeginning
  , takeFromEnd
  , takeFromMiddle
  ) where

import qualified Data.Text as T
import           Data.Text (Text)
import qualified Harmonic.Evaluation.Database.Query as Q

-- | Parse composer string preserving input order
-- Returns list of (name, normalized weight) tuples in order of appearance
parseComposersWithOrder :: Text -> [(Text, Double)]
parseComposersWithOrder input
  | T.null (T.strip input) || T.strip input == "*" = []
  | total <= 0 = pairs
  | otherwise  = [ (n, w / total) | (n, w) <- pairs ]
  where
    pairs = fst (Q.parseComposerTokens input)
    total = sum (map snd pairs)

-- | Generate portmanteau from composer string (preserving input order)
-- Takes weighted portions from beginning\/middle\/end based on POSITION
-- Returns Nothing for "*", empty input, or "none" (offline mode)
makePortmanteau :: Text -> Maybe Text
makePortmanteau input
  | Q.isOfflineSeek input = Nothing
  | otherwise = case parseComposersWithOrder input of
      []               -> Nothing
      [(name, _)]      -> Just (T.toTitle name)
      composers
        | any ((== "*") . fst) composers -> Nothing
        | otherwise -> Just . T.toTitle . T.concat $ buildFragments composers
  where
    buildFragments composers = zipWith extractPart [0..] composers
      where
        total = length composers
        extractPart idx (name, weight) = extractByPosition idx total name weight

-- | Extract characters from name based on position in list
extractByPosition :: Int -> Int -> Text -> Double -> Text
extractByPosition idx total name weight
  | idx == 0           = takeFromBeginning name weight  -- First
  | idx == total - 1   = takeFromEnd name weight        -- Last
  | otherwise          = takeFromMiddle name weight     -- Middle

-- | Take a leading fragment of a name, sized by the composer's blend weight.
-- Used for the first name in a blend. Always yields at least one character.
takeFromBeginning :: Text -> Double -> Text
takeFromBeginning name weight =
  let chars = max 1 (ceiling (fromIntegral (T.length name) * weight))
   in T.take chars name

-- | Take a trailing fragment, sized by blend weight. Used for the last name
-- in a blend, so the portmanteau ends on a real word ending.
takeFromEnd :: Text -> Double -> Text
takeFromEnd name weight =
  let len = T.length name
      chars = max 1 (ceiling (fromIntegral len * weight))
   in T.drop (len - chars) name

-- | Take a centred fragment, sized by blend weight. Used for names between
-- the first and last in a blend. Ties favour earlier characters.
takeFromMiddle :: Text -> Double -> Text
takeFromMiddle name weight =
  let len = T.length name
      chars = max 1 (ceiling (fromIntegral len * weight))
      start = (len - chars) `div` 2  -- Center, favor earlier chars
   in T.take chars (T.drop start name)
