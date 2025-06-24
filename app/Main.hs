module Main (main) where

import Control.Monad (when)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Racc.Repl (Repl, Step (..), handleEnd, handleLine, initialRepl, prompt)
import Racc.Style (Style (..))
import System.Console.ANSI (hSupportsANSIColor)
import System.IO
  ( hFlush,
    hIsTerminalDevice,
    hSetEncoding,
    isEOF,
    mkTextEncoding,
    stdin,
    stdout,
  )

main :: IO ()
main = do
  -- Formulas are printed in Unicode, whatever the locale. Transliteration
  -- replaces invalid input bytes instead of throwing an exception.
  utf8 <- mkTextEncoding "UTF-8//TRANSLIT"
  hSetEncoding stdin utf8
  hSetEncoding stdout utf8
  color <- hSupportsANSIColor stdout
  interactive <- hIsTerminalDevice stdin
  when interactive (TIO.putStr banner)
  loop interactive (if color then Ansi else Plain) initialRepl

loop :: Bool -> Style -> Repl -> IO ()
loop interactive style = go
  where
    go :: Repl -> IO ()
    go repl = do
      when interactive (TIO.putStr (prompt repl))
      hFlush stdout
      eof <- isEOF
      if eof
        then TIO.putStr (handleEnd repl)
        else do
          line <- TIO.getLine
          case handleLine style line repl of
            Continue next output -> TIO.putStr output *> go next
            Exit output -> TIO.putStr output

banner :: Text
banner =
  T.unlines
    [ "⠀⠀⠀⠀⢀⣠⠤⠒⠒⠒⠒⠒⠒⠤⠤⣀⣀⣀⣀⣀⡤⠤⠤⠄⠤⡤⣲⣽⡇⠀",
      "⠀⠀⡠⠖⠉⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠉⠁⠉⠁⠀⠀⠚⠛⠿⠰⠟⣿⡇⠀",
      "⠀⡴⠁⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⡏⠀⠀⠀⠀⠙⡄⠀",
      "⢰⠁⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⣇⠀⢸⣿⣷⣦⡇⠀",
      "⣼⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⢀⠀⠀⠀⠀⠀⠀⠀⠀⠀⢀⡿⠷⣄⠉⠛⠈⠀⠀",
      "⣇⠀⠀⠀⠀⣧⠀⠀⠀⠀⠀⠈⢦⠀⠀⠀⠀⠀⠀⠀⠀⣼⣆⠀⠈⢂⠀⣀⣡⠀",
      "⠹⣴⣿⣶⣶⣿⣆⠀⠀⠀⠀⠀⠈⣷⡀⠀⠀⠀⠀⠀⠰⠿⠿⠦⠤⠶⣷⣿⣧⣄",
      "⠀⢻⣩⣶⣿⣾⣏⠢⠀⠀⠀⠀⠀⢻⠈⠑⢄⠀⠀⢀⠃⠀⠀⠀⠀⠀⠀⠀⠀⠀",
      "⠀⠈⠿⢋⣥⣶⣿⣆⠑⡀⠀⠀⠀⡞⠀⠀⠈⢶⣀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀",
      "⠀⠀⠈⢼⡿⠋⢀⣠⣵⡘⢦⣤⣬⣤⣴⣤⣄⠘⠿⠶⠄⠀⠀⠀⠀⠀⠀⠀⠀⠀",
      "⠀⠀⠀⠀⠁⢴⣿⡟⠉⢑⡌⠉⠉⠉⠛⠳⠄⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀",
      "⠀⠀⠀⠀⠀⠀⠙⢄⣾⡿⠃⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀⠀",
      "",
      "Welcome to the Racc proof assistant!",
      "Enter a formula to prove it, ':help' for help, or ':quit' to exit.",
      ""
    ]
