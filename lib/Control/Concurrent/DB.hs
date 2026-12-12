module Control.Concurrent.DB (DB(..), runDB) where

import Control.Concurrent.Async
import Control.Concurrent.STM
import Control.Exception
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

addSine :: TVar DB -> TChan (IO ()) -> Sine -> STM ()
addSine db jb s = do
  d <- readTVar db
  case d of
    DB dbs -> do
      writeTVar db $ DB $ Sin s : dbs
      writeTChan jb $ sine $ findSine <$> readTVar db
    _ -> throwSTM $ DBErr "invalid state"

runDB :: IO ()
runDB = do
  db <- newTVarIO $ DB []
  jb <- newTChanIO
  race_ (kybd db jb) $ replicateConcurrently_ 64 $ forever $ join $ atomically $ readTChan jb

kybd :: TVar DB -> TChan (IO ()) -> IO ()
kybd db jb = hSetBuffering stdin NoBuffering >> hSetEcho stdin False >> loop
  where
    loop = do
      c <- getChar
      case c of
        'q' -> return ()
        'w' -> atomically (addSine db jb $ Sine 44100 0.5 0 440) >> loop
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

newtype DBErr = DBErr String
  deriving (Eq, Read, Show)

instance Exception DBErr
