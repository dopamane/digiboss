module Control.Concurrent.DB (DBH(..), DB(..), Osc(..),V(..), newDB, runDB
 ,sig,osc,play,mix,split,amp,delay,wav,input,output
 ,readLabel,splitLabel,lookupDB,modifyDB,readSamples,DBErr(..)) where

import Control.Concurrent.Async
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import Data.Binary.Get
import qualified Data.ByteString as BSS
import qualified Data.ByteString.Lazy as BS
import Data.Function
import Data.Functor
import Data.List
import Data.Maybe
import Data.Rap
import Data.Sequence (Seq)
import qualified Data.Sequence as S
import Data.Wav
import Numeric.Natural
import System.IO
import System.Process

data DBH = DBH{conc::Int,qlen::Natural,csiz::Int,db::TVar [DB],jb::TChan (IO ())}

newDB :: Int -> Natural -> Int -> STM DBH
newDB c q s = DBH c q s <$> newTVar [] <*> newTChan

data DB
  = Sig String [Double] (TBQueue [Double])
  | -- | sample rate, amplitude, offset, frequency
    Osc String Osc Double Double Double V (TBQueue [Double]) | Play String String Int
  | Mix String [String] (TBQueue [Double]) | Split String String [TBQueue [Double]]
  | -- | name, input, sample rate, max delay, delay
    Delay String String Double Double V (TBQueue [Double]) | Amp String String V (TBQueue [Double])
  | Wave FilePath (TBQueue [Double]) | Fun String String (TBQueue [Double])
  | Input String Handle (TBQueue [Double]) | Output String String Handle
  deriving Eq

data Osc = Sine | Saw | Square V deriving Eq

-- | value either stream or constant
data V = S String | C Double deriving Eq

readLabel :: DB -> String
readLabel d = case d of
  Sig n _ _ -> n
  Osc n _ _ _ _ _ _ -> n
  Play n _ _ -> n
  Mix n _ _ -> n
  Split n _ _ -> n
  Delay n _ _ _ _ _ -> n
  Amp n _ _ _ -> n
  Fun n _ _ -> n
  Wave n _ -> n
  Input n _ _ -> n
  Output n _ _ -> n

splitLabel :: String -> (String,String)
splitLabel = fmap (drop 1) . span (/= '-')

lookupDB :: String -> [DB] -> Maybe DB
lookupDB lFull = find $ (l==).readLabel
  where
    (l,_) = splitLabel lFull

modifyDB :: String -> (DB -> DB) -> [DB] -> [DB]
modifyDB lFull f = map $ \d -> applyWhen (readLabel d == l) f d
  where
    (l,_) = splitLabel lFull

runDB :: DBH -> IO ()
runDB h = replicateConcurrently_ (conc h) $ forever $ join $ atomically $ readTChan $ jb h

-- | name,samples
sig :: DBH -> String -> [Double] -> STM ()
sig h n s = newTBQueue (qlen h) >>= \q -> do
  modifyTVar' (db h) (Sig n s q:)
  writeTChan (jb h) $ loop s
  where
    loop ds = join $ atomically $ readTVar (db h) >>= \d -> case lookupDB n d of
      Just (Sig _ _ q) -> do
        let (samples,rest) = splitAt (csiz h) ds
            samples' = take (csiz h) $ samples ++ replicate (csiz h) 0
        writeTBQueue q samples' $> loop rest
      _ -> return $ return ()

-- | name,type,sample rate,amplitude,offset,frequency
osc :: DBH -> String -> Osc -> Double -> Double -> Double -> V -> STM ()
osc h n s sr a o f = newTBQueue (qlen h) >>= \q -> do
  modifyTVar' (db h) (Osc n s sr a o f q:)
  writeTChan (jb h) $ runOsc h n

runOsc :: DBH -> String -> IO ()
runOsc h n = readTVarIO (db h) >>= \d -> case lookupDB n d of
  Just (Osc _ _ _ _ o _ _) -> go o
  _ -> return ()
  where
    go phi = join $ atomically $ readTVar (db h) >>= \d -> case lookupDB n d of
      Just (Osc _ s sr a _ f q) -> do
        fs <- case f of
          C c  -> return $ replicate (csiz h) c
          S s' -> readSamples h d s'
        ds <- case s of
          Square (C c) -> return $ replicate (csiz h) c
          Square (S s') -> readSamples h d s'
          _ -> return $ replicate (csiz h) 0
        let (phi', samples) = phaseAccum sr fs ds phi $ \p dty -> case s of
              Sine -> a*sin(2*pi*p)
              Saw  -> a*(2*p-1)
              Square _ | p < dty -> a
                       | otherwise -> -a
        writeTBQueue q samples $> go phi'
      _ -> return $ return ()

phaseAccum :: Double -> [Double] -> [Double] -> Double -> (Double -> Double -> Double)
  -> (Double, [Double])
phaseAccum sr fs ds phi g = mapAccumL step phi $ zip fs ds
  where
    step p (f,d) = (if p' >= 1 then p'-1 else p', g p d)
      where
        p' = p + f / sr

-- | name,input,sample rate
play :: DBH -> String -> String -> Int -> STM ()
play h n i sr = do
  modifyTVar' (db h) (Play n i sr:)
  writeTChan  (jb h) $ runPlay h n sr

runPlay :: DBH -> String -> Int -> IO ()
runPlay h n sr = withCreateProcess (aplay sr) $ \ihM ohM ehM _ -> case (ihM,ohM,ehM) of
  (Just ih, Just oh, Just eh) -> race_ (ignore oh) $ race_ (ignore eh) $
    hSetBuffering ih NoBuffering >> hSetBinaryMode ih True >> loop ih
  _ -> throwIO $ DBErr $ "runPlay: " ++n++ ": process misconfigured"
  where
    loop ih = join $ atomically $ readTVar (db h) >>= \d -> case lookupDB n d of
      Just (Play _ i _) -> do
        samples <- readSamples h d i
        return $ do
          either (throwIO . DBErr . (unwords ["runPlay:",n++":"]++)) (BS.hPutStr ih) $
            denorm 16 $ map clip samples
          loop ih
      _ -> return $ return ()

aplay :: Int -> CreateProcess
aplay sr = (proc "aplay" args){std_in=CreatePipe,std_out=CreatePipe,std_err=CreatePipe}
  where
    args = ["-t", "raw", "-f", "S16_LE", "-r", show sr, "-c", "1"]

ignore :: Handle -> IO a
ignore h = forever $ void $ BSS.hGetSome h 4096

clip :: Double -> Double
clip d
  | d >  1 =  1
  | d < -1 = -1
  | otherwise = d

-- | name,inputs
mix :: DBH -> String -> [String] -> STM ()
mix h n is = do
  q <- newTBQueue $ qlen h
  modifyTVar' (db h) (Mix n is q:)
  writeTChan (jb h) loop
  where
    loop = join $ atomically $ readTVar (db h) >>= \d -> case lookupDB n d of
      Just (Mix _ is' q) -> do
        ins <- mapM (readSamples h d) is'
        writeTBQueue q $ map sum $ transpose ins
        return loop
      _ -> return $ return ()

-- | name,input,count
split :: DBH -> String -> String -> Int -> STM ()
split h n i os = do
  qs <- replicateM os $ newTBQueue $ qlen h
  modifyTVar' (db h) (Split n i qs:)
  writeTChan (jb h) loop
  where
    loop = join $ atomically $ readTVar (db h) >>= \d -> case lookupDB n d of
      Just (Split _ i' qs) -> do
        inp <- readSamples h d i'
        mapM_ (`writeTBQueue` inp) qs $> loop
      _ -> return $ return ()

-- | name,input,gain
amp :: DBH -> String -> String -> V -> STM ()
amp h n i a = newTBQueue (qlen h) >>= \q -> do
  modifyTVar' (db h) (Amp n i a q:)
  writeTChan (jb h) loop
  where
    loop = join $ atomically $ readTVar (db h) >>= \d -> case lookupDB n d of
      Just (Amp _ i' v q) -> do
        is <- readSamples h d i'
        gs <- case v of
          C c' -> return $ replicate (csiz h) c'
          S s' -> readSamples h d s'
        writeTBQueue q $ zipWith (*) is gs
        return loop
      _ -> return $ return ()

-- | name,input,sample rate,max delay,delay
delay :: DBH -> String -> String -> Double -> Double -> V -> STM ()
delay h n i sr md t = newTBQueue (qlen h) >>= \q -> do
  modifyTVar' (db h) (Delay n i sr md t q:)
  writeTChan (jb h) $ loop $ ring $ round $ md*sr
  where
    loop buf = join $ atomically $ readTVar (db h) >>= \d -> case lookupDB n d of
      Just (Delay _ i' sr' md' t' q) -> do
        samples <- readSamples h d i'
        ts <- case t' of
          C c' -> return $ replicate (csiz h) c'
          S s' -> readSamples h d s'
        let (buf', samples') = mapAccumL (stepRing $ round $ md'*sr') buf $
                                 zip (map (round.(*sr')) ts) samples
        writeTBQueue q samples' $> loop buf'
      _ -> return $ return ()

type Ring = (Seq Double, Int)

ring :: Int -> Ring
ring cap = (S.replicate cap 0,0)

stepRing :: Int -> Ring -> (Int,Double) -> (Ring, Double)
stepRing cap (b,w) (d,a) = ((b',(w+1)`mod`cap), S.index b' r)
  where
    b' = S.update w a b
    r | i < 0 = i + cap
      | otherwise = i
      where
        i = w - d

wav :: DBH -> FilePath -> STM ()
wav h f = newTBQueue (qlen h) >>= \q -> do
  modifyTVar' (db h) (Wave f q:)
  writeTChan (jb h) $ BS.readFile f >>= \bs -> case toWav $ runGet getRap bs of
    Left err -> throwIO $ DBErr $ unwords ["runWav:",f++":","decode error:",err]
    Right (Wav [_, Aud io]) -> loop io
    Right _ -> throwIO $ DBErr $ "runWav: unsupported format: " ++ f
  where
    loop w = join $ atomically $ readTVar (db h) >>= \d -> case lookupDB f d of
      Just (Wave _ q) -> do
        let (samples, rest) = splitAt (csiz h) w
            samples' = take (csiz h) $ samples ++ replicate (csiz h) 0
        writeTBQueue q samples' $> loop rest
      _ -> return $ return ()

input :: DBH -> String -> Handle -> STM ()
input h n io = newTBQueue (qlen h) >>= \q -> do
  modifyTVar' (db h) (Input n io q:)
  writeTChan (jb h) $ loop =<< BS.hGetContents io
  where
    loop bs = join $ atomically $ readTVar (db h) >>= \d -> case lookupDB n d of
      Just (Input _ _ q) -> do
        let bsLen = fromIntegral $ csiz h * 2
            (sbs, rest) = BS.splitAt bsLen bs
            sbs' = BS.take bsLen $ sbs <> BS.replicate bsLen 0x00
        case norm 16 sbs' of
          Left err -> throwSTM $ DBErr $ unwords ["input:",n++":","norm:",err]
          Right samples -> writeTBQueue q samples $> loop rest
      _ -> return $ return ()

output :: DBH -> String -> String -> Handle -> STM ()
output h n i o = modifyTVar' (db h) (Output n i o:) >> writeTChan (jb h) loop
  where
    loop = join $ atomically $ readTVar (db h) >>= \d -> case lookupDB n d of
      Just (Output _ i' o') -> readSamples h d i' >>= \samples -> case denorm 16 samples of
        Left err -> throwSTM $ DBErr $ unwords ["output:",n++":","denorm:",err]
        Right bs -> return $ BS.hPut o' bs >> loop
      _ -> return $ return ()

readSamples :: DBH -> [DB] -> String -> STM [Double]
readSamples h d n = case lookupDB n d of
  Just (Sig _ _ iq) -> readChunk iq
  Just (Osc _ _ _ _ _ _ iq) -> readChunk iq
  Just (Mix _ _ iq) -> readChunk iq
  Just (Split _ _ iqs) -> readChunk $ iqs !! read (snd $ splitLabel n)
  Just (Amp _ _ _ iq) -> readChunk iq
  Just Play{} -> return $ replicate (csiz h) 0
  Just (Delay _ _ _ _ _ iq) -> readChunk iq
  Just (Fun _ _ iq) -> readChunk iq
  Just (Wave _ iq) -> readChunk iq
  Just (Input _ _ iq) -> readChunk iq
  Just Output{} -> return $ replicate (csiz h) 0
  Nothing -> return $ replicate (csiz h) 0
  where
    readChunk = fmap (fromMaybe $ replicate (csiz h) 0) . tryReadTBQueue

newtype DBErr = DBErr String
  deriving Eq
instance Show DBErr where
  show (DBErr s) = "digiboss: " ++ s
instance Exception DBErr
