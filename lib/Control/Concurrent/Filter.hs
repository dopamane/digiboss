module Control.Concurrent.Filter (moog,ladder,Biquad(..),biquad) where

import Control.Concurrent.DB
import Control.Concurrent.STM
import Control.Monad
import Data.Functor

-- | name, input, sample rate, freq cutoff, resonance
moog :: DBH -> String -> String -> Double -> V -> V -> STM ()
moog h n i sr f k = newTBQueue (qlen h) >>= \q -> do
  modifyTVar' (db h) (Fun n i q:)
  writeTChan (jb h) $ loop (0,0,0,0,0)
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
        let (state',samples') = moogStep state sr fs ks is
        writeTBQueue q samples' $> loop state'
      _ -> return $ return ()

moogStep :: (Double,Double,Double,Double,Double) -> Double -> [Double]
  -> [Double] -> [Double] -> ((Double,Double,Double,Double,Double),[Double])
moogStep (p1,p2,p3,p4,d) sr fcs ks is = ((p1',p2',p3',p4',d'),stage4)
  where
    gs = moogg sr <$> fcs
    (p1',stage1) = ladder p1 gs $ zipWith (+) is feedback
    (p2',stage2) = ladder p2 gs stage1
    (p3',stage3) = ladder p3 gs stage2
    (p4',stage4) = ladder p4 gs stage3
    (d',z) = delayZ d stage4
    feedback = zipWith (*) (negate <$> ks) z

ladder :: Double -> [Double] -> [Double] -> (Double,[Double])
ladder prev g i = (prev',o)
  where
    o = zipWith (+) feedback $ zipWith (*) g i
    (prev',y) = delayZ prev o
    feedback = zipWith (*) (map (1-) g) y

moogg :: Double -> Double -> Double
moogg sr fc = 2*pi*fc/sr

delayZ :: Double -> [Double] -> (Double,[Double])
delayZ s [] = (s,[])
delayZ s i = (last i,s:init i)

-- | state,g,x -> (state',y)
lpf :: Double -> Double -> Double -> (Double,Double)
lpf s g x = (s',y)
  where
    s' = y+z
    y  = z+s
    z  = (x-s)*g/(1+g)

ladder' :: (Double,Double,Double,Double) -> Double -> Double -> Double
  -> ((Double,Double,Double,Double),Double)
ladder' (s1,s2,s3,s4) k g x = ((s1',s2',s3',s4'),y4)
  where
    (s1',y1) = lpf s1 g $ (x-k*(s1*g**3+s2*g**2+s3*g+s4))/(1+k*g**4)
    (s2',y2) = lpf s2 g y1
    (s3',y3) = lpf s3 g y2
    (s4',y4) = lpf s4 g y3

data Biquad=Biquad{a1::V,a2::V,b0::V,b1::V,b2::V}

-- | direct form 1 https://en.wikipedia.org/wiki/Digital_biquad_filter
-- name, sample rate, coeffs. in=\"nameinput\" out=\"nameout-0\"
biquad :: DBH -> String -> Double -> Biquad -> STM ()
biquad h n sr bq = do
  -- left
  split h (name "insplit") (name "input") 2
  amp h (name "b0") (name "insplit-0") (b0 bq)
  mix h (name "mix") [name "b0",name "b1",name"b2",name"na1",name"na2"]
  delay h (name "d0") (name "insplit-1") sr (1/sr) $ C $ 1/sr
  split h (name "d0split") (name "d0") 2
  amp h (name "b1") (name "d0split-0") (b1 bq)
  delay h (name "d1") (name "d0split-1") sr (1/sr) $ C $ 1/sr
  amp h (name "b2") (name "d1") (b2 bq)
  -- right
  split h (name "out") (name "mix") 2
  delay h (name "d2") (name "out-1") sr (1/sr) $ C $ 1/sr
  split h (name "d2split") (name "d2") 2
  amp h (name "a1") (name "d2split-0") (a1 bq)
  amp h (name "na1") (name "a1") $ C (-1)
  delay h (name "d3") (name "d2split-1") sr (1/sr) $ C $ 1/sr
  amp h (name "a2") (name "d3") (a2 bq)
  amp h (name "na2") (name "a2") $ C (-1)
  where
    name = (n++)
