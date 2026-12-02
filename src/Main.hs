module Main where

import Control.Exception (SomeAsyncException, SomeException, catch, fromException, throwIO)
import qualified Data.Text as Text
import qualified Data.Text.IO as TextIO
import System.Environment (getArgs)
import System.Exit (ExitCode (ExitFailure), exitWith)
import System.IO (hFlush, hSetEncoding, stdout, utf8)

import Cli.Parse
import Cli.Render
import Core
import Core.Run
import Platform

main :: IO ()
main = do
  hSetEncoding stdout utf8
  args <- map Text.pack <$> getArgs
  parsed <- parseArgs args
  result <- case parsed of
    Left failure -> pure (Left failure)
    Right Schema -> pure (Right OutSchema)
    Right command -> runBlind (withDesktop (\d -> runCommand d command)) `catch` desktopError
  either (TextIO.putStrLn . renderFailure) (TextIO.putStr . renderOutput) result
  hFlush stdout
  either (exitWith . ExitFailure . exitCodeOf . failSlug) (const (pure ())) result
  where
    desktopError (err :: SomeException)
      | Just _ <- fromException @SomeAsyncException err = throwIO err
      | otherwise = pure (Left (unexpected "Could not run the desktop command"))
