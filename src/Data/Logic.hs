{-| Umbrella re-export of the whole logic engine: expressions, covers, tri-state
primitives, and dual-rail expansion. Import @Data.Logic@ to get everything. -}
module Data.Logic
  ( module Data.Logic.Expression
  , module Data.Logic.Cover
  , module Data.Logic.TriState
  , module Data.Logic.DualRail
  ) where

import Data.Logic.Expression
import Data.Logic.DualRail
import Data.Logic.Cover
import Data.Logic.TriState
