module Main (main) where

import Control.Concurrent.DB
import Control.Concurrent.STM
import Data.Version
import Options.Applicative
import Paths_digiboss

main :: IO ()
main = do
  j <- customExecParser (prefs $ showHelpOnError <> showHelpOnEmpty) $
    info (parser <**> simpleVersioner (showVersion version) <**> helper) $
    progDesc "DigiBoss realtime synthesizer"
  runDB =<< atomically (newDB j 64 64)

type CLI = Int

parser :: Parser CLI
parser = option auto $ short 'j' <> metavar "INT" <> value 64 <> showDefault
  <> help "max concurrent jobs"
