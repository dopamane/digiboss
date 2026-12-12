module Control.Concurrent.DB (runDB) where

import Control.Concurrent.Async
import Control.Concurrent.STM
import qualified Data.ByteString.Lazy as BS
import Data.Wav
import System.IO

newtype DB = DB Sine

runDB :: IO ()
runDB = do
  hSetBuffering stdin NoBuffering
  hSetEcho stdin False
  db <- newTVarIO $ DB $ Sine 44100 0.5 0 440
  concurrently_ (ctrl db) (sine $ (\(DB s) -> s) <$> readTVar db)

ctrl :: TVar DB -> IO ()
ctrl db = loop
  where
    loop = do
      c <- getChar
      case c of
        'a' -> atomically (modifyTVar' db $ \(DB s) -> DB $ incAmp s) >> loop
        's' -> atomically (modifyTVar' db $ \(DB s) -> DB $ decAmp s) >> loop
        'd' -> atomically (modifyTVar' db $ \(DB s) -> DB $ incFreq s) >> loop
        'f' -> atomically (modifyTVar' db $ \(DB s) -> DB $ decFreq s) >> loop
        _   -> loop

-- | sine gen with sample rate, amplitude, offset, frequency
data Sine = Sine Double Double Double Double

sine :: STM Sine -> IO ()
sine sineSTM = go 0
  where
    go phi = do
      Sine sr a _ f <- atomically sineSTM
      either fail BS.putStr $ denorm 16 [a*sin(2*pi*phi)]
      let phi' = phi + f / sr
      go $ if phi' >= 1 then phi' - 1 else phi'

incAmp :: Sine -> Sine
incAmp (Sine sr a o f) = Sine sr (a+0.1) o f

decAmp :: Sine -> Sine
decAmp (Sine sr a o f) = Sine sr (a-0.1) o f

incFreq :: Sine -> Sine
incFreq (Sine sr a o f) = Sine sr a o (f+10)

decFreq :: Sine -> Sine
decFreq (Sine sr a o f) = Sine sr a o (f-10)
