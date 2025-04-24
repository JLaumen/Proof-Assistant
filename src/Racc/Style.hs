-- | Terminal styling. This is the only module that knows about escape codes.
module Racc.Style
  ( Style (..),
    bold,
    failure,
    success,
    accent,
  )
where

import Data.Text (Text)

data Style
  = Plain
  | Ansi
  deriving (Eq, Show)

bold, failure, success, accent :: Style -> Text -> Text
bold = sgr "1"
failure = sgr "1;31"
success = sgr "1;32"
accent = sgr "36"

sgr :: Text -> Style -> Text -> Text
sgr code style text = case style of
  Plain -> text
  Ansi -> "\ESC[" <> code <> "m" <> text <> "\ESC[0m"
