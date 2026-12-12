module Control.Concurrent.DB (runDB) where

import Control.Concurrent.Async
import Control.Concurrent.STM
import Control.Monad
import qualified Data.ByteString.Lazy as BS
import Data.Wav
import System.IO

data DB = DB [DB] | Sin Sine

modifySine :: (Sine -> Sine) -> DB -> DB
modifySine f = go
  where
    go (DB dbs) = DB $ go <$> dbs
    go (Sin s) = Sin $ f s

findSine :: DB -> Either String Sine
findSine (DB (Sin s:_)) = Right s
findSine _ = Left "cannot find sine"

runDB :: IO ()
runDB = do
  hSetBuffering stdin NoBuffering
  hSetEcho stdin False
  db <- newTVarIO $ DB [Sin $ Sine 44100 0.5 0 440]
  jb <- newTChanIO
  run jb $ ctrl db
  run jb $ sine $ findSine <$> readTVar db
  replicateConcurrently_ 64 $ forever $ join $ atomically $ readTChan jb

run :: TChan (IO ()) -> IO () -> IO ()
run jb = atomically . writeTChan jb

ctrl :: TVar DB -> IO ()
ctrl db = loop
  where
    loop = do
      c <- getChar
      case c of
        'q' -> return ()
        'a' -> atomically (modifyTVar' db $ modifySine incAmp) >> loop
        's' -> atomically (modifyTVar' db $ modifySine decAmp) >> loop
        'd' -> atomically (modifyTVar' db $ modifySine incFreq) >> loop
        'f' -> atomically (modifyTVar' db $ modifySine decFreq) >> loop
        _   -> loop

-- | sine gen with sample rate, amplitude, offset, frequency
data Sine = Sine Double Double Double Double

sine :: STM (Either String Sine) -> IO ()
sine sineSTM = go 0
  where
    go phi = do
      Sine sr a _ f <- either fail return =<< atomically sineSTM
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
