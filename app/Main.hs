module Main (main) where

import Control.Exception (bracket_, evaluate)
import Control.Monad (unless, void, when)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import GHC.Clock (getMonotonicTime)
import Racc.Repl
  ( Animation (..),
    Repl,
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
    hideCursor,
    setCursorPosition,
    showCursor,
    useAlternateScreenBuffer,
    useNormalScreenBuffer,
  )
import System.IO
  ( BufferMode (BlockBuffering, NoBuffering),
    hFlush,
    hGetBuffering,
    hGetEcho,
    hIsTerminalDevice,
    hSetBuffering,
    hSetEcho,
    hSetEncoding,
    hWaitForInput,
    isEOF,
    mkTextEncoding,
    stdin,
    stdout,
  )
import System.IO.Error (catchIOError)
import System.Timeout (timeout)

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
      Await seconds waiting animation tooLate -> do
        let result = timeout (seconds * 1000000) (evaluate animation)
            finish = maybe tooLate (\(Animation _ _ next) -> next)
        next <- if clearing then watch waiting result else result
        perform (finish next)
      Exit output -> TIO.putStr output

-- | Replace the contents of the screen.
redraw :: Text -> IO ()
redraw text = clearScreen *> setCursorPosition 0 0 *> TIO.putStr text

-- | Show a screen until the animation is ready, and then play it.
watch :: Text -> IO (Maybe Animation) -> IO (Maybe Animation)
watch waiting getAnimation = do
  -- Lines that were pasted along with the command are for the prompt.
  busy <- inputWithin 0
  buffering <- hGetBuffering stdin
  echo <- hGetEcho stdin
  -- The alternate screen keeps the frames out of the scrollback.
  let enter = useAlternateScreenBuffer *> hideCursor
      leave = showCursor *> useNormalScreenBuffer *> hFlush stdout
      listen = hSetBuffering stdin NoBuffering *> hSetEcho stdin False
      restore = hSetEcho stdin echo *> hSetBuffering stdin buffering
      display text = redraw text *> hFlush stdout
      run = do
        display waiting
        animation <- getAnimation
        animation <$ mapM_ (play display) animation
  if busy
    then getAnimation
    else bracket_ (enter *> listen) (restore *> leave) (run <* discardInput)

-- | Show the frames until Enter or Space is pressed. Other keys do nothing.
play :: (Text -> IO ()) -> Animation -> IO ()
play display (Animation delay frames _) = go frames
  where
    go = \case
      [] -> pure ()
      frame : rest -> do
        display (frame <> "\n\nPress Enter to skip")
        now <- getMonotonicTime
        skipped <- skippedBefore (now + fromIntegral delay / 1000)
        unless skipped (go rest)

    skippedBefore :: Double -> IO Bool
    skippedBefore end = do
      now <- getMonotonicTime
      pressed <- inputWithin (max 0 (ceiling ((end - now) * 1000)))
      if pressed
        then do
          key <- getChar
          if key `elem` ['\n', ' '] then pure True else skippedBefore end
        else pure False

-- | Whether there is input within a number of milliseconds. At the end of the input
-- there is nothing to wait for.
inputWithin :: Int -> IO Bool
inputWithin time = hWaitForInput stdin time `catchIOError` const (pure False)

-- | Forget the keys that were pressed, as they would invisibly become part of the
-- next command.
discardInput :: IO ()
discardInput = do
  pressed <- inputWithin 0
  when pressed (void getChar *> discardInput)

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
