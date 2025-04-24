-- | Errors that point at a part of an input line.
module Racc.Diagnostic
  ( Span (..),
    mergeSpan,
    Diagnostic (..),
    renderDiagnostic,
  )
where

import Data.Char (isControl)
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
