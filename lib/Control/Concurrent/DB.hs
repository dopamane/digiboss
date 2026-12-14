module Control.Concurrent.DB (DB(..), runDB) where

import Control.Concurrent.Async
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import qualified Data.ByteString as BSS
import qualified Data.ByteString.Lazy as BS
import Data.Function
import Data.Functor
import Data.List
import Data.Maybe
import Data.Version
import Data.Wav
import Paths_digiboss
import System.IO
import System.Process

data DB = DB [DB] | Osc String Osc Bool (TBQueue [Double]) | Play String String
  | Mix String [String] (TBQueue [Double]) | Split String String [TBQueue [Double]]
  | Delay String String Double (TBQueue [Double]) | Amp String String Double (TBQueue [Double])
  | Wave FilePath (TBQueue [Double])
  deriving Eq

addDB :: DB -> DB -> DB
addDB db (DB dbs) = DB $ db:dbs
addDB _ db = db

splitLabel :: String -> (String,String)
splitLabel l = let (pfx,sfx) = span (/= '-') l in (pfx, drop 1 sfx)

lookupLabel :: String -> DB -> Maybe DB
lookupLabel lFull = go
  where
    (l,_) = splitLabel lFull
    go (DB dbs) = listToMaybe $ mapMaybe go dbs
    go db@(Osc n _ _ _) = guard (n == l) $> db
    go db@(Play n _) = guard (n == l) $> db
    go db@(Mix n _ _) = guard (n == l) $> db
    go db@(Split n _ _) = guard (n == l) $> db
    go db@(Delay n _ _ _) = guard (n == l) $> db
    go db@(Amp n _ _ _) = guard (n == l) $> db
    go db@(Wave n _) = guard (n == l) $> db

modifyLabel :: String -> (DB -> DB) -> DB -> DB
modifyLabel lFull f = go
  where
    (l,_) = splitLabel lFull
    go (DB dbs) = DB $ map go dbs
    go db@(Osc n _ _ _) = applyWhen (n == l) f db
    go db@(Play n _) = applyWhen (n == l) f db
    go db@(Mix n _ _) = applyWhen (n == l) f db
    go db@(Split n _ _) = applyWhen (n == l) f db
    go db@(Delay n _ _ _) = applyWhen (n == l) f db
    go db@(Amp n _ _ _) = applyWhen (n == l) f db
    go db@(Wave n _) = applyWhen (n == l) f db

modifySine :: String -> (Osc -> Osc) -> DB -> DB
modifySine l f = modifyLabel l go
  where
    go (Osc n s e t) = Osc n (f s) e t
    go db = db

rmSine :: String -> DB -> DB
rmSine n (DB dbs) = DB $ filter byLabel dbs
  where
    byLabel (Osc l _ _ _) = n /= l
    byLabel _ = True
rmSine _ db = db

runOsc :: TVar DB -> TChan (IO ()) -> String -> Osc -> Bool -> STM ()
runOsc db jb n s en = do
  t <- newTBQueue qlen
  modifyTVar' db $ addDB $ Osc n s en t
  writeTChan jb $ osc db n

rmPlay :: String -> DB -> DB
rmPlay n (DB dbs) = DB $ filter byLabel dbs
  where
    byLabel (Play l _) = n /= l
    byLabel _ = True
rmPlay _ db = db

runPlay :: TVar DB -> TChan (IO ()) -> String -> String -> STM ()
runPlay db jb n i = do
  modifyTVar' db $ addDB $ Play n i
  writeTChan  jb $ play db n

rmMix :: String -> DB -> DB
rmMix l (DB dbs) = DB $ filter byLabel dbs
  where
    byLabel (Mix n _ _) = n /= l
    byLabel _ = True
rmMix _ db = db

runMix :: TVar DB -> TChan (IO ()) -> String -> [String] -> STM ()
runMix db jb n is = do
  q <- newTBQueue qlen
  modifyTVar' db $ addDB $ Mix n is q
  writeTChan jb $ mix db n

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
        "w" -> atomically (runOsc db jb "sine1" (Sine 44100 0.5 0 440) True) >> loop
        "e" -> atomically (modifyTVar' db $ rmSine "sine1") >> loop
        "r" -> atomically (runPlay db jb "play1" "mix1") >> loop
        "t" -> atomically (modifyTVar' db $ rmPlay "play1") >> loop
        "y" -> atomically (runMix db jb "mix1" ["sine1"]) >> loop
        "u" -> atomically (modifyTVar' db $ rmMix "mixer1") >> loop
        "a" -> atomically (modifyTVar' db $ modifySine "sine1" incAmp) >> loop
        "s" -> atomically (modifyTVar' db $ modifySine "sine1" decAmp) >> loop
        "d" -> atomically (modifyTVar' db $ modifySine "sine1" incFreq) >> loop
        "f" -> atomically (modifyTVar' db $ modifySine "sine1" decFreq) >> loop
        _   -> case words l of
          ["tone", hz] -> do
            atomically $ do
              runOsc db jb "sine1" (Sine 44100 0.5 0 $ read hz) True
              runPlay db jb "play1" "sine1"
            loop
          ["osc", "tog", lbl] -> do
            atomically $ modifyTVar' db $ modifyLabel lbl $ \d -> case d of
              Osc n s en q -> Osc n s (not en) q
              _ -> d
            loop
          ["new","osc","sin",lbl] -> do
            atomically $ runOsc db jb lbl (Sine 44100 0.5 0 440) False
            loop
          ("new":"mix":lbl:inp) -> do
            atomically $ runMix db jb lbl inp
            loop
          ["new","play",lbl,inp] -> do
            atomically $ runPlay db jb lbl inp
            loop
          _ -> fail $ "unknown cmd: " ++ show l

-- | sine gen with sample rate, amplitude, offset, frequency
data Osc = Sine Double Double Double Double deriving Eq

osc :: TVar DB -> String -> IO ()
osc db n = readTVarIO db >>= \d -> case lookupLabel n d of
  Just (Osc _ (Sine _ _ o _) _ _) -> go o
  _ -> return ()
  where
    go phi = join $ atomically $ readTVar db >>= \d -> case lookupLabel n d of
      Just (Osc _ (Sine sr a _ f) _ q) -> do
        let (phi', samples) = mapAccumL (step sr a f) phi [0..chunkSize - 1]
        writeTBQueue q samples $> go phi'
      _ -> return $ return ()
      where
        step sr a f p _ = let p' = p + f / sr
          in (if p' >= 1 then p'-1 else p', a*sin(2*pi*p))

chunkSize :: Int
chunkSize = 64

incAmp :: Osc -> Osc
incAmp (Sine sr a o f) = Sine sr (a+0.1) o f

decAmp :: Osc -> Osc
decAmp (Sine sr a o f) = Sine sr (a-0.1) o f

incFreq :: Osc -> Osc
incFreq (Sine sr a o f) = Sine sr a o (f+10)

decFreq :: Osc -> Osc
decFreq (Sine sr a o f) = Sine sr a o (f-10)

play :: TVar DB -> String -> IO ()
play db n = withCreateProcess aplay $ \ihM ohM ehM _ -> case (ihM,ohM,ehM) of
  (Just ih, Just oh, Just eh) -> race_ (ignore oh) $ race_ (ignore eh) $
    hSetBuffering ih NoBuffering >> hSetBinaryMode ih True >> loop ih
  _ -> throwIO $ DBErr $ n++ ": process misconfigured"
  where
    loop ih = join $ atomically $ readTVar db >>= \d -> case lookupLabel n d of
      Just (Play _ i) -> do
        samples <- case lookupLabel i d of
          Just (Osc _ _ _ q) -> readTBQueue q
          Just (Mix _ _ q) -> readTBQueue q
          Just (Split _ _ iqs) -> let (_,sfx) = splitLabel i in readTBQueue $ iqs !! read sfx
          Just _ -> throwSTM $ DBErr $ n ++ ": input not supported: " ++ i
          Nothing -> retry
        return $ do
          either (throwIO . DBErr) (BS.hPutStr ih) $ denorm 16 $ map clip samples
          loop ih
      _ -> return $ return ()

aplay :: CreateProcess
aplay = (proc "aplay" args){std_in=CreatePipe,std_out=CreatePipe,std_err=CreatePipe}
  where
    args = ["-t", "raw", "-f", "S16_LE", "-r", "44100", "-c", "1"]

ignore :: Handle -> IO a
ignore h = forever $ void $ BSS.hGetSome h 4096

clip :: Double -> Double
clip d
  | d >  1 =  1
  | d < -1 = -1
  | otherwise = d

mix :: TVar DB -> String -> IO ()
mix db n = loop
  where
    loop = join $ atomically $ readTVar db >>= \d -> case lookupLabel n d of
      Just (Mix _ is q) -> do
        ins <- forM is $ \l -> case lookupLabel l d of
          Just (Osc _ _ _ iq) -> readTBQueue iq
          Just (Mix _ _ iq) -> readTBQueue iq
          Just (Split _ _ iqs) -> let (_,sfx) = splitLabel l in readTBQueue $ iqs !! read sfx
          Just _ -> throwSTM $ DBErr $ n ++ ": input not supported: " ++ l
          Nothing -> retry
        writeTBQueue q $ map sum $ transpose ins
        return loop
      _ -> return $ return ()

split :: TVar DB -> String -> IO ()
split db n = loop
  where
    loop = join $ atomically $ readTVar db >>= \d -> case lookupLabel n d of
      Just (Split _ i qs) -> do
        inp <- case lookupLabel i d of
          Just (Osc _ _ _ iq) -> readTBQueue iq
          Just (Mix _ _ iq) -> readTBQueue iq
          Just (Split _ _ iqs) -> let (_,sfx) = splitLabel i in readTBQueue $ iqs !! read sfx
          Just _ -> throwSTM $ DBErr $ n ++ ": input not supported: " ++ show i
          Nothing -> retry
        mapM_ (`writeTBQueue` inp) qs $> loop
      _ -> return $ return ()

qlen :: Num a => a
qlen = 64

newtype DBErr = DBErr String
  deriving Eq
instance Show DBErr where
  show (DBErr s) = "digiboss: " ++ s
instance Exception DBErr

renderDB :: DB -> String
renderDB (DB dbs) = unlines $ map renderDB dbs
renderDB (Osc n (Sine sr a o f) en _) = unwords["osc",n,"sine",show sr++"/s"
  ,show a++"x",show o++"r",show f++"hz",if en then "on" else "off"]
renderDB (Play n src) = unwords ["play",n,"in="++src]
renderDB (Mix n is _) = unwords ["mix",n,unwords["in="++i|i <- is]]
renderDB (Split n i os) = unwords ["split",n,"in="++i,"out="++show (length os)]
renderDB (Delay n i t _) = unwords ["delay",n,"in="++i,show t ++ " s"]
renderDB (Amp n i g _) = unwords ["amp",n,"in="++i,show g ++ "x"]
renderDB (Wave f _) = unwords ["wav",f]

ui :: TVar DB -> IO ()
ui db = do
  hSetBuffering stdout NoBuffering
  loop =<< readTVarIO db
  where
    loop d = do
      putStr clearScreen >> putStr (display d)
      join $ atomically $ readTVar db >>= \d' -> check (d /= d') $> loop d'

display :: DB -> String
display d = unlines ["Digi₿0$$ v" ++ showVersion version, renderDB d] ++ "D₿> "

clearScreen :: String
clearScreen = "\x1b[2J\x1b[H"
