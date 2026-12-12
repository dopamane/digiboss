module Control.Concurrent.DB (runDB) where

import Control.Concurrent.Async
import Control.Concurrent.STM
import Control.Monad
import qualified Data.ByteString.Lazy as BS
import Data.Wav
import Sound.Tone
import System.IO

runDB :: IO ()
runDB = do
  hSetBuffering stdin NoBuffering
  hSetEcho stdin False
  g <- newTVarIO 0.5
  concurrently_ (ctrl g) (sine g)

ctrl :: TVar Double -> IO ()
ctrl g = loop
  where
    loop = do
      c <- getChar
      case c of
        'a' -> atomically (modifyTVar' g (+ 0.1)) >> loop
        's' -> atomically (modifyTVar' g (subtract 0.1)) >> loop
        _   -> loop

sine :: TVar Double -> IO ()
sine gainVar = go $ tone 44100 1 0 440
  where
    go t = do
      let (chunk, rest) = splitAt 4096 t
      join $ atomically $ do
        g <- readTVar gainVar
        return $ either fail BS.putStr $ denorm 16 $ map (g*) chunk
      go rest
