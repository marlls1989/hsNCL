{-# LANGUAGE FlexibleInstances, GeneralizedNewtypeDeriving,
             DeriveDataTypeable #-}

module Data.Logic.TriState where

import Data.Maybe
import Data.Bits

type TriStateLogic = Maybe Bool

instance Bounded (Maybe Bool) where
  maxBound = return True
  minBound = return False

instance Bits (Maybe Bool) where
  (Just True)  .&. (Just True)  = Just True
  (Just False) .&. _            = Just False
  _            .&. (Just False) = Just False
  _            .&. _            = Nothing

  (Just False) .|. (Just False) = Just False
  (Just True)  .|. _            = Just True
  _            .|. (Just True)  = Just True
  _            .|. _            = Nothing

  xor (Just a) (Just b) = return $ xor a b
  xor _ _ = Nothing

  complement (Just a) = return $ not a
  complement Nothing  = Nothing

  shift x 0 = x
  shift _ _ = Nothing

  rotate x _ = x

  bit 0 = return True
  bit _ = Nothing

  testBit (Just x) 0 = x
  testBit _ _ = False

  bitSizeMaybe Nothing = Nothing
  bitSizeMaybe _ = Just 1

  bitSize _ = 1
  
  isSigned _ = False
  
  popCount (Just True)  = 1
  popCount _ = 0
