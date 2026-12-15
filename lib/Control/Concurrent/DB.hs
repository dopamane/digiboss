module Control.Concurrent.DB (DB(..), V(..), runDB) where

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
import Data.Version
import Data.Wav
import Paths_digiboss
import System.IO
import System.Process

data DB = Osc String Osc Bool (TBQueue [Double]) | Play String String Int
  | Mix String [String] (TBQueue [Double]) | Split String String [TBQueue [Double]]
  | Delay String String Double (TBQueue [Double]) | Amp String String V (TBQueue [Double])
  | Wave FilePath (TBQueue [Double])
  deriving Eq

-- | value either stream or constant
data V = S String | C Double deriving Eq

readLabel :: DB -> String
readLabel db = case db of
  Osc n _ _ _ -> n
  Play n _ _ -> n
  Mix n _ _ -> n
  Split n _ _ -> n
  Delay n _ _ _ -> n
  Amp n _ _ _ -> n
  Wave n _ -> n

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

runDB :: Int -> IO ()
runDB j = do
  db <- newTVarIO []
  jb <- newTChanIO
  race_ (ui db) $ race_ (kybd db jb) $
    replicateConcurrently_ j $ forever $ join $ atomically $ readTChan jb

kybd :: TVar [DB] -> TChan (IO ()) -> IO ()
kybd db jb = hSetBuffering stdin LineBuffering >> hSetEcho stdin True >> loop
  where
    loop = getLine >>= \l -> case words l of
      ["quit"] -> return ()
      ["tone", hz] -> join $ atomically $ do
        runOsc db jb "s1" (Sine 44100 1 0 $ read hz) True
        runAmp db jb "a1" "s1" $ C 0.60
        runPlay db jb "p1" "a1" 44100
        return loop
      ["buzz", hz] -> join $ atomically $ do
        runOsc db jb "b1" (Saw 44100 0.65 0 $ read hz) True
        runAmp db jb "a1" "b1" $ C 0.60
        runPlay db jb "p1" "a1" 44100
        return loop
      ["test"] -> join $ atomically $ do
        runOsc db jb "s1" (Sine 44100 1 0 440) True
        runAmp db jb "a1" "s1" $ S "lfo"
        runPlay db jb "p1" "a1" 44100
        runOsc db jb "lfo" (Sine 44100 1 0 0.5) True
        return loop
      ["set",lbl,val] -> join $ atomically $ do
        modifyTVar' db $ modifyDB lbl $ \d -> case d of
          Osc n (Sine sr a o _) en q -> Osc n (Sine sr a o $ read val) en q
          Osc n (Saw sr a o _) en q -> Osc n (Saw sr a o $ read val) en q
          Amp n i _ q -> Amp n i (C (read val)) q
          _ -> d
        return loop
      ["tog", lbl] -> do
        atomically $ modifyTVar' db $ modifyDB lbl $ \d -> case d of
          Osc n s en q -> Osc n s (not en) q
          _ -> d
        loop
      ["sine",lbl] -> atomically (runOsc db jb lbl (Sine 44100 1 0 440) False) >> loop
      ["saw",lbl] -> atomically (runOsc db jb lbl (Saw 44100 1 0 440) False) >> loop
      ("mix":lbl:inp) -> atomically (runMix db jb lbl inp) >> loop
      ["play",lbl,inp,sr] -> atomically (runPlay db jb lbl inp $ read sr) >> loop
      ["split",lbl,inp,out] -> atomically (runSplit db jb lbl inp $ read out) >> loop
      ["amp",lbl,i,a] -> atomically (runAmp db jb lbl i $ C $ read a) >> loop
      ["rm",lbl] -> atomically (modifyTVar' db $ filter $ \d -> readLabel d /= lbl) >> loop
      ["wav",f] -> atomically (runWav db jb f) >> loop
      _ -> loop

data Osc
  = -- | sample rate, amplitude, offset, frequency
    Sine Double Double Double Double
  | -- | sample rate, amplitude, offset, frequency
    Saw Double Double Double Double
  deriving Eq

runOsc :: TVar [DB] -> TChan (IO ()) -> String -> Osc -> Bool -> STM ()
runOsc db jb n s en = do
  t <- newTBQueue qlen
  modifyTVar' db (Osc n s en t:)
  writeTChan jb $ osc db n

osc :: TVar [DB] -> String -> IO ()
osc db n = readTVarIO db >>= \d -> case lookupDB n d of
  Just (Osc _ (Sine _ _ o _) _ _) -> go o
  Just (Osc _ (Saw _ _ o _) _ _) -> go o
  _ -> return ()
  where
    go phi = join $ atomically $ readTVar db >>= \d -> case lookupDB n d of
      Just (Osc _ s en q)
        | en -> case s of
          Sine sr a _ f -> let (phi', samples) = phaseAccum sr f phi $ \p -> a*sin(2*pi*p)
            in writeTBQueue q samples $> go phi'
          Saw sr a _ f -> let (phi', samples) = phaseAccum sr f phi $ \p -> a*(2*p-1)
            in writeTBQueue q samples $> go phi'
        | otherwise -> writeTBQueue q (replicate chunkSize 0) $> go phi
      _ -> return $ return ()

phaseAccum :: Double -> Double -> Double -> (Double -> Double) -> (Double, [Double])
phaseAccum sr f phi g = mapAccumL step phi [0..chunkSize - 1]
  where
    step p _ = (if p' >= 1 then p'-1 else p', g p)
      where
        p' = p + f / sr

chunkSize :: Int
chunkSize = 64

runPlay :: TVar [DB] -> TChan (IO ()) -> String -> String -> Int -> STM ()
runPlay db jb n i sr = do
  modifyTVar' db (Play n i sr:)
  writeTChan  jb $ play db n sr

play :: TVar [DB] -> String -> Int -> IO ()
play db n sr = withCreateProcess (aplay sr) $ \ihM ohM ehM _ -> case (ihM,ohM,ehM) of
  (Just ih, Just oh, Just eh) -> race_ (ignore oh) $ race_ (ignore eh) $
    hSetBuffering ih NoBuffering >> hSetBinaryMode ih True >> loop ih
  _ -> throwIO $ DBErr $ n++ ": process misconfigured"
  where
    loop ih = join $ atomically $ readTVar db >>= \d -> case lookupDB n d of
      Just (Play _ i _) -> do
        samples <- readSamples d i
        return $ do
          either (throwIO . DBErr) (BS.hPutStr ih) $ denorm 16 $ map clip samples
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

runMix :: TVar [DB] -> TChan (IO ()) -> String -> [String] -> STM ()
runMix db jb n is = do
  q <- newTBQueue qlen
  modifyTVar' db (Mix n is q:)
  writeTChan jb loop
  where
    loop = join $ atomically $ readTVar db >>= \d -> case lookupDB n d of
      Just (Mix _ is' q) -> do
        ins <- mapM (readSamples d) is'
        writeTBQueue q $ map sum $ transpose ins
        return loop
      _ -> return $ return ()

runSplit :: TVar [DB] -> TChan (IO ()) -> String -> String -> Int -> STM ()
runSplit db jb n i os = do
  qs <- replicateM os $ newTBQueue qlen
  modifyTVar' db (Split n i qs:)
  writeTChan  jb loop
  where
    loop = join $ atomically $ readTVar db >>= \d -> case lookupDB n d of
      Just (Split _ i' qs) -> do
        inp <- readSamples d i'
        mapM_ (`writeTBQueue` inp) qs $> loop
      _ -> return $ return ()

runAmp :: TVar [DB] -> TChan (IO ()) -> String -> String -> V -> STM ()
runAmp db jb n i a = newTBQueue qlen >>= \q -> do
  modifyTVar' db (Amp n i a q:)
  writeTChan jb loop
  where
    loop = join $ atomically $ readTVar db >>= \d -> case lookupDB n d of
      Just (Amp _ i' v q) -> do
        is <- readSamples d i'
        gs <- case v of
          C c' -> return $ replicate qlen c'
          S s' -> readSamples d s'
        writeTBQueue q $ zipWith (*) is gs
        return loop
      _ -> return $ return ()

runDelay :: TVar [DB] -> TChan (IO ()) -> String -> String -> Double -> STM ()
runDelay db jb n i t = newTBQueue qlen >>= \q -> do
  modifyTVar' db (Delay n i t q:)
  b <- newTVar $ replicate (round $ t*44100) 0
  writeTChan jb $ loop b
  where
    loop b = join $ atomically $ readTVar db >>= \d -> case lookupDB n d of
      Just (Delay _ i' _ q) -> do
        samples <- readSamples d i'
        (samples', rest) <- splitAt chunkSize <$> readTVar b
        writeTBQueue q samples'
        writeTVar b $ rest ++ samples
        return $ loop b
      _ -> return $ return ()

runWav :: TVar [DB] -> TChan (IO ()) -> FilePath -> STM ()
runWav db jb f = newTBQueue qlen >>= \q -> do
  modifyTVar' db (Wave f q:)
  writeTChan jb $ BS.readFile f >>= \bs -> case toWav $ runGet getRap bs of
    Left err -> throwIO $ DBErr $ "runWav: " ++ err
    Right (Wav [_, Aud io]) -> loop $ cycle io
    Right _ -> throwIO $ DBErr $ "runWav: malformed wav: " ++ f
  where
    loop w = join $ atomically $ readTVar db >>= \d -> case lookupDB f d of
      Just (Wave _ q) -> do
        let (samples, rest) = splitAt chunkSize w
        writeTBQueue q samples $> loop rest
      _ -> return $ return ()

readSamples :: [DB] -> String -> STM [Double]
readSamples d n = case lookupDB n d of
  Just (Osc _ _ _ iq) -> readChunk iq
  Just (Mix _ _ iq) -> readChunk iq
  Just (Split _ _ iqs) -> readChunk $ iqs !! read (snd $ splitLabel n)
  Just (Amp _ _ _ iq) -> readChunk iq
  Just Play{} -> return $ replicate chunkSize 0
  Just (Delay _ _ _ iq) -> readChunk iq
  Just (Wave _ iq) -> readChunk iq
  Nothing -> return $ replicate chunkSize 0
  where
    readChunk = fmap (fromMaybe $ replicate chunkSize 0) . tryReadTBQueue

qlen :: Num a => a
qlen = 64

newtype DBErr = DBErr String
  deriving Eq
instance Show DBErr where
  show (DBErr s) = "digiboss: " ++ s
instance Exception DBErr

renderDB :: DB -> String
renderDB (Osc n s en _) = unwords["osc",n
  , case s of
      Sine sr a o f -> unwords["sine",show sr++"/s",show a++"x",show o++"r",show f++"hz"]
      Saw sr a o f -> unwords["saw",show sr++"/s",show a++"x",show o++"r",show f++"hz"]
  , if en then "on" else "off"]
renderDB (Play n src sr) = unwords ["play",n,"in="++src,show sr++"/s"]
renderDB (Mix n is _) = unwords ["mix",n,unwords["in="++i|i <- is]]
renderDB (Split n i os) = unwords ["split",n,"in="++i,"out="++show (length os)]
renderDB (Delay n i t _) = unwords ["delay",n,"in="++i,show t ++ " s"]
renderDB (Amp n i g _) = unwords ["amp",n,"in="++i, case g of
  C c -> show c ++ "x"
  S s -> "g="++s]
renderDB (Wave f _) = unwords ["wav",f]

ui :: TVar [DB] -> IO ()
ui db = hSetBuffering stdout NoBuffering >> readTVarIO db >>= loop
  where
    loop d = do
      putStr clearScreen >> putStr (display d)
      join $ atomically $ readTVar db >>= \d' -> check (d /= d') $> loop d'

display :: [DB] -> String
display d = unlines ["Digi₿0$$ v" ++ showVersion version, unlines $ renderDB <$> d] ++ "₿> "

clearScreen :: String
clearScreen = "\x1b[2J\x1b[H"
