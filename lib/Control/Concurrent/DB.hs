module Control.Concurrent.DB (runDB) where

import Control.Concurrent.Async
import Control.Concurrent.STM
import qualified Data.ByteString.Lazy as BS
import Data.Wav
import System.IO

runDB :: IO ()
runDB = do
  hSetBuffering stdin NoBuffering
  hSetEcho stdin False
  s <- newTVarIO $ Sine 44100 0.5 0 440
  concurrently_ (ctrl s) (sine s)

ctrl :: TVar Sine -> IO ()
ctrl s = loop
  where
    loop = do
      c <- getChar
      case c of
        'a' -> atomically (modifyTVar' s incAmp) >> loop
        's' -> atomically (modifyTVar' s decAmp) >> loop
        'd' -> atomically (modifyTVar' s incFreq) >> loop
        'f' -> atomically (modifyTVar' s decFreq) >> loop
        _   -> loop

-- | sine gen with sample rate, amplitude, offset, frequency
data Sine = Sine Double Double Double Double

sine :: TVar Sine -> IO ()
sine sVar = go 0
  where
    go phi = do
      Sine sr a _ f <- readTVarIO sVar
      let samp = a*sin (2*pi*phi)
          phi' = phi + f / sr
      either fail BS.putStr $ denorm 16 [samp]
      go $ if phi' >= 1 then phi' - 1 else phi'

incAmp :: Sine -> Sine
incAmp (Sine sr a o f) = Sine sr (a+0.1) o f

decAmp :: Sine -> Sine
decAmp (Sine sr a o f) = Sine sr (a-0.1) o f

incFreq :: Sine -> Sine
incFreq (Sine sr a o f) = Sine sr a o (f+10)

decFreq :: Sine -> Sine
decFreq (Sine sr a o f) = Sine sr a o (f-10)
