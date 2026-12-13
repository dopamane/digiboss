module Control.Concurrent.DB (DB(..), runDB) where

import Control.Concurrent.Async
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import qualified Data.ByteString as BSS
import qualified Data.ByteString.Lazy as BS
import Data.Function
import Data.Functor
import Data.Maybe
import Data.Version
import Data.Wav
import Paths_digiboss
import System.IO
import System.Process

data DB = DB [DB] | Sin String Sine (TBQueue Double) | Player String String
  | Mixer String [String] (TBQueue Double)
  deriving Eq

addDB :: DB -> DB -> DB
addDB db (DB dbs) = DB $ db:dbs
addDB _ db = db

lookupLabel :: String -> DB -> Maybe DB
lookupLabel l = go
  where
    go (DB dbs) = listToMaybe $ mapMaybe go dbs
    go db@(Sin n _ _) = guard (n == l) $> db
    go db@(Player n _) = guard (n == l) $> db
    go db@(Mixer n _ _) = guard (n == l) $> db

modifyLabel :: String -> (DB -> DB) -> DB -> DB
modifyLabel l f = go
  where
    go (DB dbs) = DB $ map go dbs
    go db@(Sin n _ _) = applyWhen (n == l) f db
    go db@(Player n _) = applyWhen (n == l) f db
    go db@(Mixer n _ _) = applyWhen (n == l) f db

modifySine :: String -> (Sine -> Sine) -> DB -> DB
modifySine l f = modifyLabel l go
  where
    go (Sin n s t) = Sin n (f s) t
    go db = db

lookupSine :: String -> DB -> Maybe (Sine, TBQueue Double)
lookupSine l db = case lookupLabel l db of
  Just (Sin _ s t) -> Just (s, t)
  _ -> Nothing

rmSine :: String -> DB -> DB
rmSine n (DB dbs) = DB $ filter byLabel dbs
  where
    byLabel (Sin l _ _) = n /= l
    byLabel _ = True
rmSine _ db = db

runSine :: TVar DB -> TChan (IO ()) -> String -> Sine -> STM ()
runSine db jb n s = do
  t <- newTBQueue qlen
  modifyTVar' db $ addDB $ Sin n s t
  writeTChan jb $ sine $ lookupSine n <$> readTVar db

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
runPlayer db jb n s = do
  srcM <- lookupLabel s <$> readTVar db
  let qM = case srcM of
        Just (Sin _ _ q) -> Just q
        Just (Mixer _ _ q) -> Just q
        _ -> Nothing
  case qM of
    Nothing -> return ()
    Just q -> do
      modifyTVar' db $ addDB $ Player n s
      writeTChan  jb $ player (flushTBQueue q) (existPlayer n <$> readTVar db)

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
runMixer db jb n is = do
  q <- newTBQueue qlen
  modifyTVar' db $ addDB $ Mixer n is q
  let inputs = forM is $ \inp -> do
        iM <- lookupLabel inp <$> readTVar db
        case iM of
          Just (Sin _ _ iq) -> readTBQueue iq
          Just (Mixer _ _ iq) -> readTBQueue iq
          _ -> throwSTM $ DBErr $ "mixer: input does not exist for label " ++ inp
  writeTChan jb $ mixer inputs (existMixer n <$> readTVar db) q

runDB :: IO ()
runDB = do
  db <- newTVarIO $ DB []
  jb <- newTChanIO
  race_ (ui db) $ race_ (kybd db jb) $
    replicateConcurrently_ 64 $ forever $ join $ atomically $ readTChan jb

kybd :: TVar DB -> TChan (IO ()) -> IO ()
kybd db jb = hSetBuffering stdin LineBuffering >> hSetEcho stdin True >> loop
  where
    loop = do
      l <- getLine
      case l of
        "q" -> return ()
        "w" -> atomically (runSine db jb "sine1" $ Sine 44100 0.5 0 440) >> loop
        "e" -> atomically (modifyTVar' db $ rmSine "sine1") >> loop
        "r" -> atomically (runPlayer db jb "player1" "mixer1") >> loop
        "t" -> atomically (modifyTVar' db $ rmPlayer "player1") >> loop
        "y" -> atomically (runMixer db jb "mixer1" ["sine1"]) >> loop
        "u" -> atomically (modifyTVar' db $ rmMixer "mixer1") >> loop
        "a" -> atomically (modifyTVar' db $ modifySine "sine1" incAmp) >> loop
        "s" -> atomically (modifyTVar' db $ modifySine "sine1" decAmp) >> loop
        "d" -> atomically (modifyTVar' db $ modifySine "sine1" incFreq) >> loop
        "f" -> atomically (modifyTVar' db $ modifySine "sine1" decFreq) >> loop
        _   -> case words l of
          ["tone", hz] -> do
            atomically $ do
              runSine db jb "sine1" $ Sine 44100 0.5 0 $ read hz
              runPlayer db jb "player1" "sine1"
            loop
          _ -> loop

-- | sine gen with sample rate, amplitude, offset, frequency
data Sine = Sine Double Double Double Double deriving Eq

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
player samplesSTM existsSTM = race_ (atomically $ check . not =<< existsSTM) $
  withCreateProcess aplay $ \ihM ohM ehM _ -> case (ihM,ohM,ehM) of
    (Just ih, Just oh, Just eh) -> race_ (ignore oh) $ race_ (ignore eh) $ do
      hSetBuffering ih NoBuffering >> hSetBinaryMode ih True
      forever $ atomically samplesSTM >>= \samples ->
        either (throwIO . DBErr) (BS.hPutStr ih) $ denorm 16 $ map clip samples
    _ -> throwIO $ DBErr "player: process misconfigured"
  where
    ignore h = forever $ void $ BSS.hGetSome h 4096

aplay :: CreateProcess
aplay = (proc "aplay" args){std_in=CreatePipe,std_out=CreatePipe,std_err=CreatePipe}
  where
    args = ["-t", "raw", "-f", "S16_LE", "-r", "44100", "-c", "1"]

clip :: Double -> Double
clip d
  | d >  1 =  1
  | d < -1 = -1
  | otherwise = d

mixer :: STM [Double] -> STM Bool -> TBQueue Double -> IO ()
mixer inputsSTM existsSTM out = race_ (atomically $ check . not =<< existsSTM) $
  forever $ atomically $ writeTBQueue out . sum =<< inputsSTM

qlen :: Num a => a
qlen = 4096

newtype DBErr = DBErr String
  deriving Eq
instance Show DBErr where
  show (DBErr s) = "digiboss: " ++ s
instance Exception DBErr

renderDB :: DB -> String
renderDB (DB dbs) = unlines $ map renderDB dbs
renderDB (Sin n _ _) = "sine " ++ n
renderDB (Player n src) = unwords ["player",n,"src="++src]
renderDB (Mixer n is _) = unwords ["mixer",n,unwords["src="++i|i <- is]]

ui :: TVar DB -> IO ()
ui db = do
  hSetBuffering stdout NoBuffering
  loop =<< readTVarIO db
  where
    loop d = do
      putStr clearScreen >> putStr (display d)
      join $ atomically $ readTVar db >>= \d' -> check (d /= d') $> loop d'

display :: DB -> String
display d = unlines ["Digi₿0$$ v" ++ showVersion version, renderDB d] ++ "> "

clearScreen :: String
clearScreen = "\x1b[2J\x1b[H"
