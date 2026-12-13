module Control.Concurrent.DB (DB(..), runDB) where

import Control.Concurrent.Async
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import qualified Data.ByteString.Lazy as BS
import Data.Maybe
import Data.Wav
import System.IO

data DB = DB [DB] | Sin String Sine (TBQueue Double) | Player String String
  | Mixer String [String] (TBQueue Double)

modifySine :: String -> (Sine -> Sine) -> DB -> DB
modifySine l f (DB dbs) = DB $ map byLabel dbs
  where
    byLabel (Sin n s t) | n == l = Sin n (f s) t
    byLabel db = db
modifySine _ _ db = db

lookupSine :: String -> DB -> Maybe (Sine, TBQueue Double)
lookupSine l (DB dbs) = listToMaybe [(s,t) | Sin n s t <- dbs, n == l]
lookupSine _ _ = Nothing

addSine :: String -> Sine -> TBQueue Double -> DB -> DB
addSine n s t (DB dbs) = DB $ Sin n s t : dbs
addSine _ _ _ db = db

rmSine :: String -> DB -> DB
rmSine n (DB dbs) = DB $ filter byLabel dbs
  where
    byLabel (Sin l _ _) = n /= l
    byLabel _ = True
rmSine _ db = db

runSine :: TVar DB -> TChan (IO ()) -> String -> Sine -> STM ()
runSine db jb n s = do
  t <- newTBQueue 4096
  modifyTVar' db $ addSine n s t
  writeTChan jb $ sine $ lookupSine n <$> readTVar db

addPlayer :: String -> String -> DB -> DB
addPlayer l s (DB dbs) = DB $ Player l s : dbs
addPlayer _ _ db = db

existPlayer :: String -> DB -> Bool
existPlayer l (DB dbs) = any match dbs
  where
    match (Player n _) = n == l
    match _ = False
existPlayer _ _ = False

rmPlayer :: String -> DB -> DB
rmPlayer n (DB dbs) = DB $ filter byLabel dbs
  where
    byLabel (Player l _) = n /= l
    byLabel _ = True
rmPlayer _ db = db

runPlayer :: TVar DB -> TChan (IO ()) -> String -> String -> STM ()
runPlayer db jb n sn = do
  sM <- lookupSine sn <$> readTVar db
  case sM of
    Nothing -> return ()
    Just (_, q) -> do
      modifyTVar' db $ addPlayer n sn
      writeTChan  jb $ player (flushTBQueue q) (existPlayer n <$> readTVar db)

addMixer :: String -> [String] -> TBQueue Double -> DB -> DB
addMixer n inps out (DB dbs) = DB $ Mixer n inps out : dbs
addMixer _ _ _ db = db

lookupMixer :: String -> DB -> Maybe ([String], TBQueue Double)
lookupMixer l (DB dbs) = listToMaybe [(inps,out)|Mixer n inps out <- dbs, n==l]
lookupMixer _ _ = Nothing

existMixer :: String -> DB -> Bool
existMixer l = isJust . lookupMixer l

rmMixer :: String -> DB -> DB
rmMixer l (DB dbs) = DB $ filter byLabel dbs
  where
    byLabel (Mixer n _ _) = n /= l
    byLabel _ = True
rmMixer _ db = db

runMixer :: TVar DB -> TChan (IO ()) -> String -> [String] -> STM ()
runMixer db jb n os = do
  q <- newTBQueue 4096
  modifyTVar' db $ addMixer n os q
  writeTChan jb $ mixer undefined undefined undefined -- $ lookupSine n <$> readTVar db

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
        'r' -> atomically (runPlayer db jb "player1" "sine1") >> loop
        't' -> atomically (modifyTVar' db $ rmPlayer "player1") >> loop
        'a' -> atomically (modifyTVar' db $ modifySine "sine1" incAmp) >> loop
        's' -> atomically (modifyTVar' db $ modifySine "sine1" decAmp) >> loop
        'd' -> atomically (modifyTVar' db $ modifySine "sine1" incFreq) >> loop
        'f' -> atomically (modifyTVar' db $ modifySine "sine1" decFreq) >> loop
        _   -> loop

-- | sine gen with sample rate, amplitude, offset, frequency
data Sine = Sine Double Double Double Double

sine :: STM (Maybe (Sine, TBQueue Double)) -> IO ()
sine sineSTM = do
  sM <- atomically sineSTM
  case sM of
    Nothing -> return ()
    Just (Sine _ _ o _, _) -> go o
  where
    go phi = join $ atomically $ do
      sM <- sineSTM
      case sM of
        Nothing -> return $ return ()
        Just (Sine sr a _ f, q) -> do
          writeTBQueue q $ a*sin(2*pi*phi)
          let phi' = phi + f / sr
          return $ go $ if phi' >= 1 then phi' - 1 else phi'

incAmp :: Sine -> Sine
incAmp (Sine sr a o f) = Sine sr (a+0.1) o f

decAmp :: Sine -> Sine
decAmp (Sine sr a o f) = Sine sr (a-0.1) o f

incFreq :: Sine -> Sine
incFreq (Sine sr a o f) = Sine sr a o (f+10)

decFreq :: Sine -> Sine
decFreq (Sine sr a o f) = Sine sr a o (f-10)

player :: STM [Double] -> STM Bool -> IO ()
player samplesSTM existsSTM = hSetBuffering stdout NoBuffering >> loop
  where
    loop = join $ atomically $ do
      e <- existsSTM
      if not e then return (return ()) else do
        samples <- samplesSTM
        return $ either fail BS.putStr (denorm 16 samples) >> loop

mixer :: STM [Double] -> STM Bool -> TBQueue Double -> IO ()
mixer inputsSTM existsSTM out = loop
  where
    loop = join $ atomically $ do
      e <- existsSTM
      if not e then return (return ()) else do
        writeTBQueue out . sum =<< inputsSTM
        return loop

newtype DBErr = DBErr String
  deriving (Eq, Read, Show)

instance Exception DBErr
