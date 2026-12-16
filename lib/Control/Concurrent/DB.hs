module Control.Concurrent.DB (DBH(..), DB(..), Osc(..),V(..), newDB, runDB) where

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
import Numeric.Natural
import Paths_digiboss
import System.IO
import System.Process

data DBH = DBH{conc::Int,qlen::Natural,csiz::Int,db::TVar [DB],jb::TChan (IO ())}

newDB :: Int -> Natural -> Int -> STM DBH
newDB c q s = DBH c q s <$> newTVar [] <*> newTChan

data DB
  = -- | sample rate, amplitude, offset, frequency
    Osc String Osc Double Double Double Double (TBQueue [Double]) | Play String String Int
  | Mix String [String] (TBQueue [Double]) | Split String String [TBQueue [Double]]
  | Delay String String Double (TBQueue [Double]) | Amp String String V (TBQueue [Double])
  | Wave FilePath (TBQueue [Double])
  deriving Eq

data Osc = Sine | Saw deriving Eq

-- | value either stream or constant
data V = S String | C Double deriving Eq

readLabel :: DB -> String
readLabel d = case d of
  Osc n _ _ _ _ _ _ -> n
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

runDB :: DBH -> IO ()
runDB h = race_ (ui h) $ race_ (kybd h) $
  replicateConcurrently_ (conc h) $ forever $ join $ atomically $ readTChan $ jb h

kybd :: DBH -> IO ()
kybd h = hSetBuffering stdin LineBuffering >> hSetEcho stdin True >> loop
  where
    loop = getLine >>= \l -> case words l of
      ["quit"] -> return ()
      ["tone", hz] -> join $ atomically $ do
        runOsc h "s1" Sine 44100 1 0 $ read hz
        runAmp h "a1" "s1" $ C 0.60
        runPlay h "p1" "a1" 44100
        return loop
      ["buzz", hz] -> join $ atomically $ do
        runOsc h "b1" Saw 44100 0.65 0 $ read hz
        runAmp h "a1" "b1" $ C 0.60
        runPlay h "p1" "a1" 44100
        return loop
      ["test"] -> join $ atomically $ do
        runOsc h "s1" Sine 44100 1 0 440
        runAmp h "a1" "s1" $ S "lfo"
        runPlay h "p1" "a1" 44100
        runOsc h "lfo" Sine 44100 1 0 0.5
        return loop
      ["set",lbl,val] -> join $ atomically $ do
        modifyTVar' (db h) $ modifyDB lbl $ \d -> case d of
          Osc n s sr a o _ q -> Osc n s sr a o (read val) q
          Amp n i _ q -> Amp n i (C (read val)) q
          _ -> d
        return loop
      ["tog", lbl] -> do
        atomically $ modifyTVar' (db h) $ modifyDB lbl $ \d -> case d of
          Osc n s sr _ o f q -> Osc n s sr 0 o f q
          _ -> d
        loop
      ["sine",lbl] -> atomically (runOsc h lbl Sine 44100 1 0 440) >> loop
      ["saw",lbl] -> atomically (runOsc h lbl Saw 44100 1 0 440) >> loop
      ("mix":lbl:inp) -> atomically (runMix h lbl inp) >> loop
      ["play",lbl,inp,sr] -> atomically (runPlay h lbl inp $ read sr) >> loop
      ["split",lbl,inp,out] -> atomically (runSplit h lbl inp $ read out) >> loop
      ["amp",lbl,i,a] -> atomically (runAmp h lbl i $ C $ read a) >> loop
      ["rm",lbl] -> atomically (modifyTVar' (db h) $ filter $ \d -> readLabel d /= lbl) >> loop
      ["wav",f] -> atomically (runWav h f) >> loop
      _ -> loop

runOsc :: DBH -> String -> Osc -> Double -> Double -> Double -> Double -> STM ()
runOsc h n s sr a o f = newTBQueue (qlen h) >>= \q -> do
  modifyTVar' (db h) (Osc n s sr a o f q:)
  writeTChan (jb h) $ osc h n

osc :: DBH -> String -> IO ()
osc h n = readTVarIO (db h) >>= \d -> case lookupDB n d of
  Just (Osc _ _ _ _ o _ _) -> go o
  _ -> return ()
  where
    go phi = join $ atomically $ readTVar (db h) >>= \d -> case lookupDB n d of
      Just (Osc _ s sr a _ f q) ->
        let (phi', samples) = phaseAccum (csiz h) sr f phi $ \p -> case s of
              Sine -> a*sin(2*pi*p)
              Saw  -> a*(2*p-1)
        in writeTBQueue q samples $> go phi'
      _ -> return $ return ()

phaseAccum :: Int -> Double -> Double -> Double -> (Double -> Double) -> (Double, [Double])
phaseAccum chunkSize sr f phi g = mapAccumL step phi [0..chunkSize - 1]
  where
    step p _ = (if p' >= 1 then p'-1 else p', g p)
      where
        p' = p + f / sr

runPlay :: DBH -> String -> String -> Int -> STM ()
runPlay h n i sr = do
  modifyTVar' (db h) (Play n i sr:)
  writeTChan  (jb h) $ play h n sr

play :: DBH -> String -> Int -> IO ()
play h n sr = withCreateProcess (aplay sr) $ \ihM ohM ehM _ -> case (ihM,ohM,ehM) of
  (Just ih, Just oh, Just eh) -> race_ (ignore oh) $ race_ (ignore eh) $
    hSetBuffering ih NoBuffering >> hSetBinaryMode ih True >> loop ih
  _ -> throwIO $ DBErr $ n++ ": process misconfigured"
  where
    loop ih = join $ atomically $ readTVar (db h) >>= \d -> case lookupDB n d of
      Just (Play _ i _) -> do
        samples <- readSamples h d i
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

runMix :: DBH -> String -> [String] -> STM ()
runMix h n is = do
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

runSplit :: DBH -> String -> String -> Int -> STM ()
runSplit h n i os = do
  qs <- replicateM os $ newTBQueue $ qlen h
  modifyTVar' (db h) (Split n i qs:)
  writeTChan (jb h) loop
  where
    loop = join $ atomically $ readTVar (db h) >>= \d -> case lookupDB n d of
      Just (Split _ i' qs) -> do
        inp <- readSamples h d i'
        mapM_ (`writeTBQueue` inp) qs $> loop
      _ -> return $ return ()

runAmp :: DBH -> String -> String -> V -> STM ()
runAmp h n i a = newTBQueue (qlen h) >>= \q -> do
  modifyTVar' (db h) (Amp n i a q:)
  writeTChan (jb h) loop
  where
    loop = join $ atomically $ readTVar (db h) >>= \d -> case lookupDB n d of
      Just (Amp _ i' v q) -> do
        is <- readSamples h d i'
        gs <- case v of
          C c' -> return $ replicate (fromIntegral $ qlen h) c'
          S s' -> readSamples h d s'
        writeTBQueue q $ zipWith (*) is gs
        return loop
      _ -> return $ return ()

runDelay :: DBH -> String -> String -> Double -> STM ()
runDelay h n i t = newTBQueue (qlen h) >>= \q -> do
  modifyTVar' (db h) (Delay n i t q:)
  b <- newTVar $ replicate (round $ t*44100) 0
  writeTChan (jb h) $ loop b
  where
    loop b = join $ atomically $ readTVar (db h) >>= \d -> case lookupDB n d of
      Just (Delay _ i' _ q) -> do
        samples <- readSamples h d i'
        (samples', rest) <- splitAt (csiz h) <$> readTVar b
        writeTBQueue q samples'
        writeTVar b $ rest ++ samples
        return $ loop b
      _ -> return $ return ()

runWav :: DBH -> FilePath -> STM ()
runWav h f = newTBQueue (qlen h) >>= \q -> do
  modifyTVar' (db h) (Wave f q:)
  writeTChan (jb h) $ BS.readFile f >>= \bs -> case toWav $ runGet getRap bs of
    Left err -> throwIO $ DBErr $ "runWav: " ++ err
    Right (Wav [_, Aud io]) -> loop $ cycle io
    Right _ -> throwIO $ DBErr $ "runWav: malformed wav: " ++ f
  where
    loop w = join $ atomically $ readTVar (db h) >>= \d -> case lookupDB f d of
      Just (Wave _ q) -> do
        let (samples, rest) = splitAt (csiz h) w
        writeTBQueue q samples $> loop rest
      _ -> return $ return ()

readSamples :: DBH -> [DB] -> String -> STM [Double]
readSamples h d n = case lookupDB n d of
  Just (Osc _ _ _ _ _ _ iq) -> readChunk iq
  Just (Mix _ _ iq) -> readChunk iq
  Just (Split _ _ iqs) -> readChunk $ iqs !! read (snd $ splitLabel n)
  Just (Amp _ _ _ iq) -> readChunk iq
  Just Play{} -> return $ replicate (csiz h) 0
  Just (Delay _ _ _ iq) -> readChunk iq
  Just (Wave _ iq) -> readChunk iq
  Nothing -> return $ replicate (csiz h) 0
  where
    readChunk = fmap (fromMaybe $ replicate (csiz h) 0) . tryReadTBQueue

newtype DBErr = DBErr String
  deriving Eq
instance Show DBErr where
  show (DBErr s) = "digiboss: " ++ s
instance Exception DBErr

renderDB :: DB -> String
renderDB (Osc n s sr a o f _) = unwords["osc",n, case s of
      Sine -> "sine"
      Saw -> "saw"
  , show sr++"/s",show a++"x",show o++"r",show f++"hz"
  ]
renderDB (Play n src sr) = unwords ["play",n,"in="++src,show sr++"/s"]
renderDB (Mix n is _) = unwords ["mix",n,unwords["in="++i|i <- is]]
renderDB (Split n i os) = unwords ["split",n,"in="++i,"out="++show (length os)]
renderDB (Delay n i t _) = unwords ["delay",n,"in="++i,show t ++ " s"]
renderDB (Amp n i g _) = unwords ["amp",n,"in="++i, case g of
  C c -> show c ++ "x"
  S s -> "g="++s]
renderDB (Wave f _) = unwords ["wav",f]

ui :: DBH -> IO ()
ui h = hSetBuffering stdout NoBuffering >> readTVarIO (db h) >>= loop
  where
    loop d = do
      putStr clearScreen >> putStr (display d)
      join $ atomically $ readTVar (db h) >>= \d' -> check (d /= d') $> loop d'

display :: [DB] -> String
display d = unlines ["Digi₿0$$ v" ++ showVersion version, unlines $ renderDB <$> d] ++ "₿> "

clearScreen :: String
clearScreen = "\x1b[2J\x1b[H"
