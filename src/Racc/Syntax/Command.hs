-- | The commands that can be entered at each prompt.
module Racc.Syntax.Command
  ( Meta (..),
    metaNames,
    TopCommand (..),
    parseTopCommand,
    ProofCommand (..),
    parseProofCommand,
    proofCommandHelp,
    renderTactic,
  )
where

import Data.Foldable (find, toList)
import Data.Text (Text)
import Data.Text qualified as T
import Racc.Diagnostic (Diagnostic, mergeSpan, suggestClosest)
import Racc.Logic.Formula (Formula, prettyFormula)
import Racc.Logic.Tactic (Name, Tactic (..))
import Racc.Syntax.Error (SyntaxError (..))
import Racc.Syntax.Parser
  ( Parser,
    advance,
    completeFormula,
    peek,
    peekSecond,
    reject,
    runParser,
  )
import Racc.Syntax.Token (Token (..), TokenKind (..))

-- | Commands that are available everywhere.
data Meta
  = Help
  | Quit
  deriving (Bounded, Enum, Eq, Show)

-- | The full name of a command and its abbreviation.
metaNames :: Meta -> (Text, Text)
metaNames = \case
  Help -> (":help", ":h")
  Quit -> (":quit", ":q")

data TopCommand
  = Prove !Formula
  | TopMeta !Meta
  deriving (Eq, Show)

data ProofCommand
  = Run !Tactic
  | Auto
  | Undo
  | ProofMeta !Meta
  deriving (Eq, Show)

parseTopCommand :: Text -> Either Diagnostic TopCommand
parseTopCommand = runParser $ do
  token <- peek
  case tokKind token of
    TokColon -> TopMeta <$> meta
    _ -> Prove <$> completeFormula

parseProofCommand :: Text -> Either Diagnostic ProofCommand
parseProofCommand = runParser $ do
  token <- peek
  case tokKind token of
    TokColon -> ProofMeta <$> meta
    TokWord word -> case find ((== word) . entryName) entries of
      Just entry -> do
        let usage = entryUsage entry
        advance *> entryArguments entry usage <* end usage
      Nothing -> reject (tokSpan token) (UnknownTactic word (suggestClosest word suggestions))
    _ -> reject (tokSpan token) (ExpectedTactic token)
  where
    suggestions = map entryName entries <> fullMetaNames

-- | The usage and a summary of every command specific to proofs.
proofCommandHelp :: [(Text, Text)]
proofCommandHelp = [(entryUsage entry, entrySummary entry) | entry <- entries]

data Entry = Entry
  { entryName :: !Text,
    entryParameters :: !Text,
    entrySummary :: !Text,
    -- | Parses the arguments, given the usage for error messages.
    entryArguments :: !(Text -> Parser ProofCommand)
  }

entryUsage :: Entry -> Text
entryUsage entry = T.stripEnd (entryName entry <> " " <> entryParameters entry)

entries :: [Entry]
entries =
  [ Entry "intro" "[h]" "goal a -> b: assume h : a, then prove b" $
      fmap (Run . Intro) . optionalName,
    Entry "exact" "h" "close the goal with hypothesis h" $
      fmap (Run . Exact) . name,
    Entry "assumption" "" "close the goal with any matching hypothesis" $
      constant (Run Assumption),
    Entry "apply" "h" "use h : a -> ... -> goal, then prove each premise" $
      fmap (Run . Apply) . name,
    Entry "split" "" "goal a /\\ b: prove a, then b" $
      constant (Run Split),
    Entry "left" "" "goal a \\/ b: prove a" $
      constant (Run LeftSide),
    Entry "right" "" "goal a \\/ b: prove b" $
      constant (Run RightSide),
    Entry "destruct" "h [x y]" "split h : a /\\ b, do cases on h : a \\/ b, or use h : False" $
      \usage -> Run <$> (Destruct <$> name usage <*> optionalNames usage),
    Entry "trivial" "" "close the goal True" $
      constant (Run Trivial),
    Entry "exfalso" "" "prove False instead of the goal" $
      constant (Run Exfalso),
    Entry "have" "[h :] f" "prove f, then continue with h : f" $
      const (Run <$> (Have <$> optionalLabel <*> completeFormula)),
    Entry "auto" "" "search for a proof of the goal" $
      constant Auto,
    Entry "undo" "" "take back the latest step" $
      constant Undo
  ]
  where
    constant = const . pure

-- | A tactic as it can be entered.
renderTactic :: Tactic -> Text
renderTactic = \case
  Intro h -> T.unwords ("intro" : toList h)
  Exact h -> "exact " <> h
  Assumption -> "assumption"
  Apply h -> "apply " <> h
  Split -> "split"
  LeftSide -> "left"
  RightSide -> "right"
  Destruct h names -> T.unwords (["destruct", h] <> foldMap (\(x, y) -> [x, y]) names)
  Trivial -> "trivial"
  Exfalso -> "exfalso"
  Have h f -> "have " <> foldMap (<> " : ") h <> prettyFormula f

fullMetaNames :: [Text]
fullMetaNames = map (fst . metaNames) [minBound ..]

-- | A colon followed by the name of a command.
meta :: Parser Meta
meta = do
  colon <- peek
  advance
  token <- peek
  case tokKind token of
    TokWord word -> do
      let command = ":" <> word
      case find (isCalled command) [minBound ..] of
        Just found -> found <$ advance <* end (fst (metaNames found))
        Nothing ->
          reject (mergeSpan (tokSpan colon) (tokSpan token)) $
            UnknownCommand available command (suggestClosest command fullMetaNames)
    _ -> reject (tokSpan colon) (ExpectedCommand available token)
  where
    isCalled command candidate =
      let (full, short) = metaNames candidate in command `elem` [full, short]
    available =
      [ "'" <> full <> "' ('" <> short <> "')"
      | (full, short) <- map metaNames [minBound ..]
      ]

name :: Text -> Parser Name
name usage = do
  token <- peek
  case tokKind token of
    TokWord word -> word <$ advance
    _ -> reject (tokSpan token) (ExpectedName usage token)

unlessAtEnd :: Parser a -> Parser (Maybe a)
unlessAtEnd parser = do
  token <- peek
  case tokKind token of
    TokEnd -> pure Nothing
    _ -> Just <$> parser

optionalName :: Text -> Parser (Maybe Name)
optionalName usage = unlessAtEnd (name usage)

optionalNames :: Text -> Parser (Maybe (Name, Name))
optionalNames usage = unlessAtEnd ((,) <$> name usage <*> name usage)

-- | A name followed by a colon, as opposed to the start of a formula.
optionalLabel :: Parser (Maybe Name)
optionalLabel = do
  first <- peek
  second <- peekSecond
  case (tokKind first, tokKind second) of
    (TokWord word, TokColon) -> Just word <$ advance <* advance
    _ -> pure Nothing

end :: Text -> Parser ()
end usage = do
  token <- peek
  case tokKind token of
    TokEnd -> pure ()
    _ -> reject (tokSpan token) (ExtraArgument usage token)
