module Control.Concurrent.Filter (Biquad(..),biquad) where

import Control.Concurrent.DB
import Control.Concurrent.STM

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

-- | 1-pole lpf
ladder :: DBH -> String -> Double -> V -> STM ()
ladder h n sr fc = do
  case fc of
    S fcName -> amp h (name "g") fcName $ C $ (2*pi)/sr
    C fcConst -> undefined
  amp h (name "a1") (name "in") $ S $ name "g"
  mix h (name "mix") [name "g", name "1g"]
  split h (name "out") (name "mix") 2
  delay h (name "delay") (name "out-1") sr (1/sr) $ C $ 1/sr
  amp h (name "a2") (name "delay") undefined
  where
    name = (n++)
