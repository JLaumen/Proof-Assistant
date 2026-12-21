module Main (main) where

import Control.Monad (when)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Racc.Repl
  ( Repl,
    Step (..),
    handleEnd,
    handleLine,
    initialRepl,
    prompt,
    screen,
    welcome,
  )
import Racc.Style (Style (..))
import System.Console.ANSI
  ( clearScreen,
    hSupportsANSI,
    hSupportsANSIColor,
    setCursorPosition,
  )
import System.IO
  ( BufferMode (BlockBuffering),
    hFlush,
    hIsTerminalDevice,
    hSetBuffering,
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
  -- Send each screen to the terminal at once, so that it does not flicker.
  hSetBuffering stdout (BlockBuffering Nothing)
  color <- hSupportsANSIColor stdout
  interactive <- hIsTerminalDevice stdin
  when interactive (TIO.putStr banner)
  ansi <- hSupportsANSI stdout
  -- Only clear what a person is looking at, not a log or a pipe.
  loop interactive (interactive && ansi) (if color then Ansi else Plain)

-- | Read and handle lines, given whether to show prompts and whether to clear the
-- screen.
loop :: Bool -> Bool -> Style -> IO ()
loop interactive clearing style = go initialRepl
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
          perform (handleLine style line repl)

    perform :: Step -> IO ()
    perform = \case
      Continue next output -> do
        if clearing then redraw (screen style next) else TIO.putStr output
        go next
      Exit output -> TIO.putStr output

-- | Replace the contents of the screen.
redraw :: Text -> IO ()
redraw text = clearScreen *> setCursorPosition 0 0 *> TIO.putStr text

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
      welcome,
      ""
    ]
