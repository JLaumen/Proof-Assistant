module Racc.Syntax.Lexer
  ( Stream (..),
    tokenize,
  )
where

import Data.Char (isAsciiLower, isAsciiUpper, isDigit, isSpace)
import Data.List (find)
import Data.Text (Text)
import Data.Text qualified as T
import Racc.Diagnostic (Diagnostic, Span (..))
import Racc.Syntax.Error (SyntaxError (..), failAt)
import Racc.Syntax.Token (Connective (..), Token (..), TokenKind (..), connectiveSpellings)

-- | The remaining tokens. The final 'TokEnd' repeats forever, so there is always
-- a next token.
data Stream = !Token :> Stream

infixr 5 :>

tokenize :: Text -> Either Diagnostic Stream
tokenize = go 0 []
  where
    go :: Int -> [Token] -> Text -> Either Diagnostic Stream
    go offset scanned input = case T.uncons input of
      Nothing ->
        let end = Token TokEnd (Span offset offset) "" :> end
         in Right (foldl' (flip (:>)) end scanned)
      Just (c, rest)
        | isSpace c -> go (offset + 1) scanned rest
        | isNameStart c ->
            let word = T.takeWhile isNameChar input
             in emit (wordKind word) word
        | isDigit c ->
            let word = T.takeWhile isNameChar input
             in reject (NameStartsWithDigit word) word
        | Just (text, kind) <- matchPrefix operators -> emit kind text
        | Just (text, err) <- matchPrefix mistakes -> reject (err text) text
        | otherwise -> reject (UnexpectedCharacter c) (T.singleton c)
      where
        spanOf text = Span offset (offset + T.length text)
        emit kind text =
          go
            (offset + T.length text)
            (Token kind (spanOf text) text : scanned)
            (T.drop (T.length text) input)
        reject err text = failAt (spanOf text) err
        matchPrefix :: [(Text, a)] -> Maybe (Text, a)
        matchPrefix = find ((`T.isPrefixOf` input) . fst)

wordKind :: Text -> TokenKind
wordKind = \case
  "True" -> TokTrue
  "False" -> TokFalse
  word -> TokWord word

-- | No operator is a prefix of another, so the order does not matter.
operators :: [(Text, TokenKind)]
operators =
  [ ("(", TokLParen),
    (")", TokRParen),
    (":", TokColon),
    ("⊤", TokTrue),
    ("⊥", TokFalse)
  ]
    <> [ (spelling, TokConnective connective)
       | connective <- [minBound ..],
         let (ascii, unicode) = connectiveSpellings connective,
         spelling <- [ascii, unicode]
       ]

-- | Likely mistakes, tried in order after 'operators'.
mistakes :: [(Text, Text -> SyntaxError)]
mistakes =
  [ ("<=>", ForeignOperator BiImplication),
    ("==", ForeignOperator BiImplication),
    ("=>", ForeignOperator Implication),
    ("=", ForeignOperator BiImplication),
    ("&&", ForeignOperator Conjunction),
    ("&", ForeignOperator Conjunction),
    ("||", ForeignOperator Disjunction),
    ("|", ForeignOperator Disjunction),
    ("!", ForeignOperator Negation),
    ("/", IncompleteOperator Conjunction),
    ("\\", IncompleteOperator Disjunction),
    ("-", IncompleteOperator Implication),
    ("<-", IncompleteOperator BiImplication),
    ("<", IncompleteOperator BiImplication)
  ]

isNameStart :: Char -> Bool
isNameStart c = isAsciiLower c || isAsciiUpper c || c == '_'

isNameChar :: Char -> Bool
isNameChar c = isNameStart c || isDigit c || c == '\''
