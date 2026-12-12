module Control.Concurrent.DB (DB(..), runDB) where

import Control.Concurrent.Async
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import qualified Data.ByteString.Lazy as BS
import Data.Maybe
import Data.Wav
import System.IO

data DB = DB [DB] | Sin String Sine | Player String String

modifySine :: String -> (Sine -> Sine) -> DB -> DB
modifySine l f (DB dbs) = DB $ map byLabel dbs
  where
    byLabel (Sin n s) | n == l = Sin n $ f s
    byLabel db = db
modifySine _ _ db = db

lookupSine :: String -> DB -> Maybe Sine
lookupSine l (DB dbs) = listToMaybe [s | Sin n s <- dbs, n == l]
lookupSine _ _ = Nothing

addSine :: String -> Sine -> DB -> DB
addSine n s (DB dbs) = DB $ Sin n s : dbs
addSine _ _ db = db

rmSine :: String -> DB -> DB
rmSine n (DB dbs) = DB $ filter byLabel dbs
  where
    byLabel (Sin l _) = n /= l
    byLabel _ = True
rmSine _ db = db

runSine :: TVar DB -> TChan (IO ()) -> String -> Sine -> STM ()
runSine db jb n s = do
  modifyTVar' db $ addSine n s
  writeTChan jb $ sine $ lookupSine n <$> readTVar db

addPlayer :: String -> String -> DB -> DB
addPlayer l s (DB dbs) = DB $ Player l s : dbs
addPlayer _ _ db = db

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
        'w' -> atomically (runSine db jb "sine1" $ Sine 44100 0.5 0 440) >> loop
        'e' -> atomically (modifyTVar' db $ rmSine "sine1") >> loop
        'a' -> atomically (modifyTVar' db $ modifySine "sine1" incAmp) >> loop
        's' -> atomically (modifyTVar' db $ modifySine "sine1" decAmp) >> loop
        'd' -> atomically (modifyTVar' db $ modifySine "sine1" incFreq) >> loop
        'f' -> atomically (modifyTVar' db $ modifySine "sine1" decFreq) >> loop
        _   -> loop

-- | sine gen with sample rate, amplitude, offset, frequency
data Sine = Sine Double Double Double Double

sine :: STM (Maybe Sine) -> IO ()
sine sineSTM = do
  sM <- atomically sineSTM
  case sM of
    Nothing -> return ()
    Just (Sine _ _ o _) -> go o
  where
    go phi = do
      sM <- atomically sineSTM
      case sM of
        Nothing -> return ()
        Just (Sine sr a _ f) -> do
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
