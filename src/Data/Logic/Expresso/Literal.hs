{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE CPP #-}

module Data.Logic.Expresso.Literal
  ( Literal',
    Literal)where

import Prelude hiding (null, map, filter, foldr)
import Foreign
import GHC.Exts
import Data.Bits
import Data.Word
import Data.Data
import Control.DeepSeq

newtype Literal' b e = Literal { getBits :: b } deriving (Eq, Ord, NFData, Storable, Typeable, Bits)
type Literal = Literal' Integer

{-# INLINE set #-}
{-# INLINE unset #-}
set,unset :: (Bits b, Enum e) => e -> Literal' b e -> Literal' b e
set   x = (`setBit` fromEnum x)
unset x = (`clearBit` fromEnum x)

{-# INLINE empty #-}
empty :: (Bits b) => Literal' b e
empty = zeroBits

{-# INLINE null #-}
null :: (Bits b) => Literal' b e -> Bool
null = (== empty)
