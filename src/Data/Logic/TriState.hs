{-| The three-valued (tri-state) Boolean primitives at the heart of the engine.

NCL cells legitimately leave outputs /undefined/ for some input combinations, so
every function in hsNCL has not two but three regions: an ON set, an OFF set, and
an UNDEFINED (don't-care) set. This module encodes that third value by lifting an
ordinary 'Bits' type into 'Maybe', with 'Nothing' standing for "undefined".

The key contribution is the @'Bits' ('Maybe' b)@ instance: it threads
undefinedness through bitwise operations with the expected absorbing laws
(@Nothing '.&.' 0 = 0@, @Nothing '.|.' nonzero = nonzero@, but
@Nothing '.&.' nonzero = Nothing@). Because the rest of the toolset is written
against the 'Bits'\/'FiniteBits' classes, making 'Maybe' an instance is what makes
the whole engine three-valued for free. The tri-state cases in @test\/Spec.hs@
(group @"tri-state Bits"@) are the de-facto specification of these laws. -}
module Data.Logic.TriState
  ( trueB,
    falseB,
    (<-->),
    (-->),
    TriStateLogic,
    module Data.Maybe,
    module Data.Bits,
  )
where

import Data.Bits hiding (And, Not, Or)
import Data.Maybe

-- | A single three-valued logic value: @Just True@ = ON, @Just False@ = OFF,
--   @Nothing@ = undefined / don't-care. This is the scalar counterpart of the
--   three-region cover model used throughout the library.
type TriStateLogic = Maybe Bool

-- | Polymorphic Boolean constants over any 'Bits' type. @falseB@ is all-zero
--   bits; @trueB@ is its complement (all-one bits). Defined generically so they
--   work for plain integers, @BoolExpr@, and lifted 'Maybe' values alike.
trueB, falseB :: (Bits a) => a
falseB = zeroBits
trueB = complement $! falseB

-- | Lift 'FiniteBits' through 'Maybe'. An undefined value ('Nothing') reports a
--   width of @0@; a defined value defers to the wrapped type.
instance (FiniteBits b) => FiniteBits (Maybe b) where
  finiteBitSize (Just b) = finiteBitSize b
  finiteBitSize Nothing = 0

-- | The three-valued 'Bits' instance — the core abstraction of the module.
--
--   The conjunction and disjunction cases encode tri-state /absorption/: an
--   undefined operand can still force a determined result when the other operand
--   is the absorbing element, and only otherwise propagates as undefined.
--
--     * @Nothing '.&.' 0  = Just 0@   (AND with the absorbing 0 is 0)
--     * @Nothing '.&.' x  = Nothing@  (x non-zero — result genuinely undefined)
--     * @Nothing '.|.' 0  = Nothing@  (OR with 0 leaves it undefined)
--     * @Nothing '.|.' x  = Just x@   (x non-zero — OR with the absorbing 1s)
--     * @'complement' Nothing = Nothing@, @Nothing \`xor\` _ = Nothing@
--
--   Every other operator simply yields 'Nothing' whenever any operand is
--   'Nothing', i.e. undefinedness is contagious unless absorbed.
instance (Bits b) => Bits (Maybe b) where
  (Just a) .&. (Just b) = return $! a .&. b
  (Just a) .&. Nothing
    | a == zeroBits = return $! zeroBits
    | otherwise = Nothing
  Nothing .&. (Just b)
    | b == zeroBits = return $! zeroBits
    | otherwise = Nothing
  _ .&. _ = Nothing

  (Just a) .|. (Just b) = Just $! a .|. b
  (Just a) .|. Nothing
    | a == zeroBits = Nothing
    | otherwise = return a
  Nothing .|. (Just b)
    | b == zeroBits = Nothing
    | otherwise = return b
  _ .|. _ = Nothing

  xor (Just a) (Just b) = return $! xor a b
  xor _ _ = Nothing

  complement (Just a) = return $! complement a
  complement Nothing = Nothing

  shift (Just x) i = return $! shift x i
  shift Nothing _ = Nothing

  rotate (Just x) i = return $! rotate x i
  rotate Nothing _ = Nothing

  bit i = return $! bit i

  testBit (Just x) = testBit x
  testBit Nothing = const False

  bitSizeMaybe Nothing = Nothing
  bitSizeMaybe (Just x) = bitSizeMaybe x

  bitSize Nothing = 0
  bitSize (Just x) = bitSize x

  isSigned Nothing = False
  isSigned (Just x) = isSigned x

  popCount Nothing = 0
  popCount (Just x) = popCount x

-- | Logical equivalence / XNOR (@<-->@) and implication (@-->@), defined
--   generically over 'Bits' so they apply to tri-state values, @BoolExpr@, and
--   integers. @a <--> b@ is @complement (a \`xor\` b)@ (true where the operands
--   agree); @a --> b@ is @complement a .|. b@. Used e.g. by @areEquivalent@ to
--   test that two expressions agree on every assignment.
(<-->), (-->) :: (Bits a) => a -> a -> a
a <--> b = complement (a `xor` b)
a --> b = complement a .|. b
