module Main (main) where

import Control.Concurrent.DB
import Data.Version
import Options.Applicative
import Paths_digiboss

main :: IO ()
main = do
  () <- customExecParser (prefs $ showHelpOnError <> showHelpOnEmpty) $
    info (parser <**> simpleVersioner (showVersion version) <**> helper) $
    progDesc "DigiBoss realtime synthesizer"
  runDB

type CLI = ()

parser :: Parser CLI
parser = pure ()
