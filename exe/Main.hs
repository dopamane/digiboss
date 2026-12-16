module Main (main) where

import Control.Concurrent.DB
import Control.Concurrent.STM
import Data.Version
import Numeric.Natural
import Options.Applicative
import Paths_digiboss

main :: IO ()
main = do
  (j,q,s) <- customExecParser (prefs $ showHelpOnError <> showHelpOnEmpty) $
    info (parser <**> simpleVersioner (showVersion version) <**> helper) $
    progDesc "DigiBoss realtime synthesizer"
  runDB =<< atomically (newDB j q s)

parser :: Parser (Int,Natural,Int)
parser = (,,)
  <$> option auto (short 'j' <> metavar "INT" <> value 64 <> showDefault
    <> help "max concurrent jobs")
  <*> option auto (short 'q' <> metavar "INT" <> value 64 <> showDefault
    <> help "queue length")
  <*> option auto (short 's' <> metavar "INT" <> value 64 <> showDefault
    <> help "chunk size")
