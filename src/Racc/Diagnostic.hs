-- | Errors that point at a part of an input line.
module Racc.Diagnostic
  ( Span (..),
    mergeSpan,
    Diagnostic (..),
    renderDiagnostic,
    suggestClosest,
  )
where

import Data.Char (isControl)
import Data.List (minimumBy)
import Data.Ord (comparing)
import Data.Text (Text)
import Data.Text qualified as T
import Racc.Style (Style, accent, bold, failure)

-- | A half-open range of 0-based character offsets in the input.
data Span = Span
  { spanStart :: !Int,
    spanEnd :: !Int
  }
  deriving (Eq, Show)

-- | From the start of the first span to the end of the second.
mergeSpan :: Span -> Span -> Span
mergeSpan (Span start _) (Span _ end) = Span start end

data Diagnostic = Diagnostic
  { diagSpan :: !Span,
    diagMessage :: !Text,
    -- | A short remark shown next to the carets.
    diagLabel :: !Text,
    diagHint :: !Text
  }
  deriving (Eq, Show)

-- | Render a diagnostic below the input it refers to. There is always at least
-- one caret, also for an empty span at the end of the input.
renderDiagnostic :: Style -> Text -> Diagnostic -> Text
renderDiagnostic style source (Diagnostic (Span start end) message label hint) =
  T.intercalate
    "\n"
    [ failure style "error:" <> " " <> bold style message,
      gutter <> T.map blankControl source,
      gutter <> T.replicate start " " <> failure style (carets <> " " <> label),
      accent style "  = hint:" <> " " <> hint
    ]
  where
    gutter = accent style "  |" <> " "
    carets = T.replicate (max 1 (end - start)) "^"
    -- Keep the source on one line, with one column per character.
    blankControl c = if isControl c then ' ' else c

-- | The candidate closest to a misspelled word, ignoring case. Allows roughly
-- one edit for every three characters.
suggestClosest :: Text -> [Text] -> Maybe Text
suggestClosest word candidates =
  case filter ((<= limit) . snd) (map withDistance candidates) of
    [] -> Nothing
    close -> Just (fst (minimumBy (comparing snd) close))
  where
    limit = (T.length word + 1) `div` 3
    withDistance candidate =
      (candidate, editDistance (T.unpack (T.toLower word)) (T.unpack candidate))

-- | Levenshtein distance. Each row holds the cost of turning every prefix of the
-- source into the part of the target seen so far.
editDistance :: String -> String -> Int
editDistance source target =
  foldl' (\_ cost -> cost) 0 (foldl' nextRow [0 .. length source] (zip [1 ..] target))
  where
    nextRow row (i, c) = scanl (cell c) i (zip3 source row (drop 1 row))
    cell c left (s, diagonal, up) =
      min (diagonal + if s == c then 0 else 1) (1 + min left up)
