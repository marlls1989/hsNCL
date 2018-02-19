module Data.Logic.TriState
  (
    trueB,
    falseB,
    (<-->),
    (-->),
    TriStateLogic,
    module Data.Maybe,
    module Data.Bits
  )where

import Data.Maybe
import Data.Bits

type TriStateLogic = Maybe Bool

trueB, falseB :: (Bits a) => a
falseB = zeroBits
trueB = complement $! falseB

instance (FiniteBits b) => FiniteBits (Maybe b) where
  finiteBitSize (Just b) = finiteBitSize b
  finiteBitSize Nothing = 0

instance (Bits b) => Bits (Maybe b) where
  (Just a) .&. (Just b)  = return $! a .&. b
  (Just a) .&. Nothing
    | a == zeroBits = return $! zeroBits
    | otherwise     = Nothing
  Nothing  .&. (Just b)
    | b == zeroBits = return $! zeroBits
    | otherwise     = Nothing
  _ .&. _ = Nothing

  (Just a) .|. (Just b) = Just $! a .|. b
  (Just a) .|. Nothing
    | a == zeroBits = Nothing
    | otherwise     = return a
  Nothing .|. (Just b)
    | b == zeroBits = Nothing
    | otherwise     = return b
  _ .|. _ = Nothing

  xor (Just a) (Just b) = return $! xor a b
  xor _ _ = Nothing

  complement (Just a) = return $! complement a
  complement Nothing  = Nothing

  shift (Just x) i = return $! shift x i
  shift Nothing _ = Nothing

  rotate (Just x) i = return $! rotate x i
  rotate Nothing _ = Nothing

  bit i = return $! bit i

  testBit (Just x) = testBit x
  testBit Nothing = \_ -> False

  bitSizeMaybe Nothing = Nothing
  bitSizeMaybe (Just x) = bitSizeMaybe x

  bitSize Nothing = 0
  bitSize (Just x) = bitSize x

  isSigned Nothing = False
  isSigned (Just x) = isSigned x
  
  popCount Nothing  = 0
  popCount (Just x) = popCount x

(<-->), (-->) :: (Bits a) => a -> a -> a
a <--> b = complement (a `xor` b)
a  --> b = (complement a) .|. b
