module Control.Concurrent.Filter (Biquad(..),biquad) where

import Control.Concurrent.DB
import Control.Concurrent.STM

data Biquad=Biquad{a1::V,a2::V,b0::V,b1::V,b2::V}

biquad :: DBH -> String -> Biquad -> STM ()
biquad h n bq = do
  split h (name "inputsplit") (name "input") 2
  amp h (name "b0") (name "inputsplit-0") (b0 bq)
  mix h (name "mix") [name "b0",name "b1",name"b2",name"-a1",name"-a2"]
  where
    name = (n++)
