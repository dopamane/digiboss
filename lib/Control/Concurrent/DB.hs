module Control.Concurrent.DB (runDB) where

import Control.Concurrent.STM
import Control.Monad
import qualified Data.ByteString.Lazy as BS
import Data.Wav
import Sound.Tone

runDB :: IO ()
runDB = sine =<< newTVarIO 0.5

sine :: TVar Double -> IO ()
sine gainVar = go $ tone 44100 1 0 440
  where
    go t = do
      let (chunk, rest) = splitAt 4096 t
      join $ atomically $ do
        g <- readTVar gainVar
        return $ either fail BS.putStr $ denorm 16 $ map (g*) chunk
      go rest
