module Main (main) where

import Control.Concurrent.Async
import Control.Concurrent.DB
import Control.Concurrent.Filter
import Control.Concurrent.STM
import Control.Monad
import Data.Binary.Get
import qualified Data.ByteString.Lazy as BS
import Data.Functor
import Data.Int
import Data.Version
import Data.Word
import Foreign
import Numeric.Natural
import Options.Applicative
import Paths_digiboss
import System.IO

main :: IO ()
main = do
  (j,q,s,i) <- customExecParser (prefs $ showHelpOnError <> showHelpOnEmpty) $
    info (parser <**> simpleVersioner (showVersion version) <**> helper) $
    progDesc "DigiBoss realtime synthesizer"
  h <- atomically $ newDB j q s
  a <- newArrows
  race_ (ui h) $ race_ (kybd h i a) $ runDB h

parser :: Parser (Int,Natural,Int,FilePath)
parser = (,,,)
  <$> option auto (short 'j' <> metavar "INT" <> value 64 <> showDefault
    <> help "max concurrent jobs")
  <*> option auto (short 'q' <> metavar "INT" <> value 64 <> showDefault
    <> help "queue length")
  <*> option auto (short 's' <> metavar "INT" <> value 64 <> showDefault
    <> help "chunk size")
  <*> option auto (short 'e' <> metavar "FILE" <> value "/dev/input/event3" <> showDefault
    <> help "keyboard input")

ui :: DBH -> IO ()
ui h = hSetBuffering stdout NoBuffering >> readTVarIO (db h) >>= loop
  where
    loop d = do
      putStr clearScreen >> putStr (display d)
      join $ atomically $ readTVar (db h) >>= \d' -> check (d /= d') $> loop d'

display :: [DB] -> String
display d = unlines ["DigiB0$$ v" ++ showVersion version, unlines $ renderDB <$> d] ++ "B> "

renderDB :: DB -> String
renderDB (Sig n _ _) = "sig " ++ n
renderDB (Osc n s sr a o f _) = unwords["osc",n, case s of
      Sine -> "sine"
      Saw -> "saw"
      Square d -> "square " ++ case d of
        C c -> show (c*100)++"%"
        S s' -> "duty="++s'
  , show sr++"/s",show a++"x",show o++"r",case f of
    C c -> show c++"hz"
    S s' -> "f="++s'
  ]
renderDB (Play n src sr) = unwords ["play",n,"in="++src,show sr++"/s"]
renderDB (Mix n is _) = unwords ["mix",n,unwords["in="++i|i <- is]]
renderDB (Split n i os) = unwords ["split",n,"in="++i,"out="++show (length os)]
renderDB (Delay n i sr md t _) = unwords ["delay",n,"in="++i,show sr++"/s"
  ,"max="++show md ++ "s",case t of
    C c' -> show c' ++ "s"
    S s' -> "del="++s']
renderDB (Amp n i g _) = unwords ["amp",n,"in="++i, case g of
  C c -> show c ++ "x"
  S s -> "g="++s]
renderDB (Fun n i _) = unwords ["fun",n,"in="++i]
renderDB (Wave f _) = unwords ["wav",f]
renderDB (Input n _ _) = unwords ["input",n]
renderDB (Output n o _) = unwords ["output",n,o]

clearScreen :: String
clearScreen = "\x1b[2J\x1b[H"

kybd :: DBH -> FilePath -> Arrows -> IO ()
kybd h ievt arws = race_ (kybdEvents ievt arws) $
  hSetBuffering stdin LineBuffering >> hSetEcho stdin True >> loop
  where
    loop = getLine >>= \l -> case words l of
      ["quit"] -> return ()
      ["tone", hz] -> join $ atomically $ do
        osc h "s1" Sine 44100 1 0 $ toV hz
        amp h "a1" "s1" $ C 0.60
        play h "p1" "a1" 44100
        return loop
      ["buzz", hz] -> join $ atomically $ do
        osc h "b1" Saw 44100 0.65 0 $ toV hz
        amp h "a1" "b1" $ C 0.60
        play h "p1" "a1" 44100
        return loop
      ["echo",f,g] -> join $ atomically $ do
        wav h f
        mix h "mixer" [f,"amp"]
        delay h "delay" "mixer" 22050 10 $ C 3
        split h "split" "delay" 2
        amp h "amp" "split-1" $ C $ read g
        play h "play" "split-0" 22050
        return loop
      ["test"] -> join $ atomically $ do
        osc h "saw" Saw 44100 0.5 0 $ C 65.4
        osc h "lfo" Sine 44100 1 0 $ C 0.25
        amp h "amp" "lfo" $ C 100
        osc h "base" Sine 44100 350 0.25 $ C 0
        mix h "fc" ["amp","base"]
        moog h "moog" "saw" 44100 (S "fc") (C 2.5)
        play h "p1" "moog" 44100
        return loop
      ["set",lbl,val] -> join $ atomically $ do
        modifyTVar' (db h) $ modifyDB lbl $ \d -> case d of
          Osc n s sr a o _ q -> Osc n s sr a o (C $ read val) q
          Amp n i _ q -> Amp n i (C (read val)) q
          _ -> d
        return loop
      ["tog", lbl] -> do
        atomically $ modifyTVar' (db h) $ modifyDB lbl $ \d -> case d of
          Osc n s sr _ o f q -> Osc n s sr 0 o f q
          _ -> d
        loop
      ["sine",lbl] -> atomically (osc h lbl Sine 44100 1 0 $ C 440) >> loop
      ["saw",lbl] -> atomically (osc h lbl Saw 44100 1 0 $ C 440) >> loop
      ("mix":lbl:inp) -> atomically (mix h lbl inp) >> loop
      ["play",lbl,inp,sr] -> atomically (play h lbl inp $ read sr) >> loop
      ["split",lbl,inp,out] -> atomically (split h lbl inp $ read out) >> loop
      ["amp",lbl,i,a] -> atomically (amp h lbl i $ toV a) >> loop
      ["rm"] -> atomically (writeTVar (db h) []) >> loop
      ["rm",lbl] -> atomically (modifyTVar' (db h) $ filter $ \d -> readLabel d /= lbl) >> loop
      ["wav",f] -> atomically (wav h f) >> loop
      _ -> loop

data Key = KUp | KDown | KLeft | KRight deriving (Eq, Read, Show)
data KeyState = KeyPress | KeyRelease deriving (Eq, Read, Show)
type KeyChan = TChan (Key,KeyState)

-- | up, down, left, right
type Arrows = (TVar KeyState,TVar KeyState,TVar KeyState,TVar KeyState)

newArrows :: IO Arrows
newArrows = (,,,) <$> newTVarIO KeyRelease <*> newTVarIO KeyRelease
  <*> newTVarIO KeyRelease <*> newTVarIO KeyRelease

readArrows :: Arrows -> STM (KeyState,KeyState,KeyState,KeyState)
readArrows (u,d,l,r) = (,,,) <$> readTVar u <*> readTVar d <*> readTVar l <*> readTVar r

kybdEvents :: FilePath -> Arrows -> IO ()
kybdEvents f (u,d,l,r) = withBinaryFile f ReadMode $ \h -> do
  hSetBuffering h NoBuffering
  forever $ readEvent h >>= \e -> case e of
    (1,103,1) -> atomically $ writeTVar u KeyPress
    (1,103,0) -> atomically $ writeTVar u KeyRelease
    (1,108,1) -> atomically $ writeTVar d KeyPress
    (1,108,0) -> atomically $ writeTVar d KeyRelease
    (1,105,1) -> atomically $ writeTVar l KeyPress
    (1,105,0) -> atomically $ writeTVar l KeyRelease
    (1,106,1) -> atomically $ writeTVar r KeyPress
    (1,106,0) -> atomically $ writeTVar r KeyRelease
    _ -> return ()
  where
    readEvent h = runGet (getLazyByteString 16 >> (,,) <$> getWord16le
      <*> getWord16le <*> getInt32le) <$> BS.hGet h 24

arrows :: DBH -> String -> Arrows -> STM ()
arrows h n arws = newTBQueue (qlen h) >>= \q -> do
  modifyTVar' (db h) (Sig n [] q:)
  writeTChan (jb h) $ loop 150
  where
    loop v = chunk 0 v >>= \cs ->
      join $ atomically $ readTVar (db h) >>= \d -> case lookupDB n d of
        Just (Sig _ _ q) -> writeTBQueue q cs $> loop (last cs)
        _ -> return $ return ()
      where
        chunk idx vs
          | idx >= csiz h = return []
          | otherwise = atomically (readArrows arws) >>= \(u,_,_,_) -> case u of
            KeyRelease -> (vs:) <$> chunk (idx+1) vs
            KeyPress -> let vs' = vs*1.5 in (vs':) <$> chunk (idx+1) vs'
