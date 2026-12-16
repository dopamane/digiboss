module Main (main) where

import Control.Concurrent.Async
import Control.Concurrent.DB
import Control.Concurrent.STM
import Control.Monad
import Data.Functor
import Data.Version
import Numeric.Natural
import Options.Applicative
import Paths_digiboss
import System.IO

main :: IO ()
main = do
  (j,q,s) <- customExecParser (prefs $ showHelpOnError <> showHelpOnEmpty) $
    info (parser <**> simpleVersioner (showVersion version) <**> helper) $
    progDesc "DigiBoss realtime synthesizer"
  h <- atomically $ newDB j q s
  race_ (ui h) (runDB h)

parser :: Parser (Int,Natural,Int)
parser = (,,)
  <$> option auto (short 'j' <> metavar "INT" <> value 64 <> showDefault
    <> help "max concurrent jobs")
  <*> option auto (short 'q' <> metavar "INT" <> value 64 <> showDefault
    <> help "queue length")
  <*> option auto (short 's' <> metavar "INT" <> value 64 <> showDefault
    <> help "chunk size")

ui :: DBH -> IO ()
ui h = hSetBuffering stdout NoBuffering >> readTVarIO (db h) >>= loop
  where
    loop d = do
      putStr clearScreen >> putStr (display d)
      join $ atomically $ readTVar (db h) >>= \d' -> check (d /= d') $> loop d'

display :: [DB] -> String
display d = unlines ["Digi₿0$$ v" ++ showVersion version, unlines $ renderDB <$> d] ++ "₿> "

renderDB :: DB -> String
renderDB (Osc n s sr a o f _) = unwords["osc",n, case s of
      Sine -> "sine"
      Saw -> "saw"
  , show sr++"/s",show a++"x",show o++"r",show f++"hz"
  ]
renderDB (Play n src sr) = unwords ["play",n,"in="++src,show sr++"/s"]
renderDB (Mix n is _) = unwords ["mix",n,unwords["in="++i|i <- is]]
renderDB (Split n i os) = unwords ["split",n,"in="++i,"out="++show (length os)]
renderDB (Delay n i t _) = unwords ["delay",n,"in="++i,show t ++ " s"]
renderDB (Amp n i g _) = unwords ["amp",n,"in="++i, case g of
  C c -> show c ++ "x"
  S s -> "g="++s]
renderDB (Wave f _) = unwords ["wav",f]

clearScreen :: String
clearScreen = "\x1b[2J\x1b[H"
