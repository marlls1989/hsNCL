{-# LANGUAGE FlexibleInstances, GeneralizedNewtypeDeriving,
             DeriveDataTypeable #-}

module Data.Logic.TriState where

import Data.Algebra.Boolean
import Control.Conditional
import Data.Maybe
import Prelude hiding ((&&), (||), not)
import qualified Prelude as P

type TriStateLogic = Maybe Bool

instance Bounded (Maybe Bool) where
  maxBound = true
  minBound = false

instance Boolean (Maybe Bool) where
  true  = return True
  false = return False

  (Just True)  && (Just True)  = true
  (Just False) && _            = false
  _            && (Just False) = false
  _            && _            = Nothing

  (Just False)  || (Just False) = false
  (Just True)   || _            = true
  _             || (Just True)  = true
  _             || _            = Nothing

  not (Just a) = return (P.not a)
  not Nothing  = Nothing
  
  Just True  --> a = a
  Just False --> _ = false
  _          --> _ = Nothing
