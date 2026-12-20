module Control.Concurrent.Filter (moog,ladder,lpf) where

import Control.Concurrent.DB
import Control.Concurrent.STM
import Control.Monad
import Data.Functor
import Data.Traversable

-- | name, input, sample rate, freq cutoff, resonance
moog :: DBH -> String -> String -> Double -> V -> V -> STM ()
moog h n i sr f k = newTBQueue (qlen h) >>= \q -> do
  modifyTVar' (db h) (Fun n i q:)
  writeTChan (jb h) $ loop (0,0,0,0)
  where
    loop state = join $ atomically $ readTVar (db h) >>= \d -> case lookupDB n d of
      Just (Fun _ i' q) -> do
        is <- readSamples h d i'
        fs <- case f of
          C c' -> return $ replicate (csiz h) c'
          S s' -> readSamples h d s'
        ks <- case k of
          C c' -> return $ replicate (csiz h) c'
          S s' -> readSamples h d s'
        let (state',samples') = mapAccumL (moogStep sr) state $ zip3 fs ks is
        writeTBQueue q samples' $> loop state'
      _ -> return $ return ()

moogStep :: Double -> (Double,Double,Double,Double) -> (Double,Double,Double)
  -> ((Double,Double,Double,Double),Double)
moogStep sr s (fc,k,x) = ladder s k g x
  where
    g = tan $ pi*fc/sr

ladder :: (Double,Double,Double,Double) -> Double -> Double -> Double
  -> ((Double,Double,Double,Double),Double)
ladder (s1,s2,s3,s4) k g x = ((s1',s2',s3',s4'),y4)
  where
    g' = g/(1+g)
    r  = 1/(1+g)
    u  = (x-k*r*(s1*g'**3+s2*g'**2+s3*g'+s4))/(1+k*g'**4)
    (s1',y1) = lpf s1 g u
    (s2',y2) = lpf s2 g y1
    (s3',y3) = lpf s3 g y2
    (s4',y4) = lpf s4 g y3

-- | state,g,x -> (state',y)
lpf :: Double -> Double -> Double -> (Double,Double)
lpf s g x = (s',y)
  where
    s' = y+z
    y  = z+s
    z  = (x-s)*g/(1+g)
