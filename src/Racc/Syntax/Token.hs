module Racc.Syntax.Token
  ( Connective (..),
    connectiveName,
    connectiveSpellings,
    Token (..),
    TokenKind (..),
    describeToken,
  )
where

import Data.Text (Text)
import Racc.Diagnostic (Span)

data Connective
  = Negation
  | Conjunction
  | Disjunction
  | Implication
  | BiImplication
  deriving (Bounded, Enum, Eq, Show)

connectiveName :: Connective -> Text
connectiveName = \case
  Negation -> "negation"
  Conjunction -> "conjunction"
  Disjunction -> "disjunction"
  Implication -> "implication"
  BiImplication -> "bi-implication"

-- | The ASCII and Unicode spelling of a connective.
connectiveSpellings :: Connective -> (Text, Text)
connectiveSpellings = \case
  Negation -> ("~", "¬")
  Conjunction -> ("/\\", "∧")
  Disjunction -> ("\\/", "∨")
  Implication -> ("->", "→")
  BiImplication -> ("<->", "↔")

data TokenKind
  = TokConnective !Connective
  | TokTrue
  | TokFalse
  | TokLParen
  | TokRParen
  | TokColon
  | TokWord !Text
  | TokEnd
  deriving (Eq, Show)

data Token = Token
  { tokKind :: !TokenKind,
    tokSpan :: !Span,
    -- | The token as written in the input.
    tokText :: !Text
  }
  deriving (Eq, Show)

describeToken :: Token -> Text
describeToken token = case tokKind token of
  TokEnd -> "end of input"
  _ -> "'" <> tokText token <> "'"
