{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeSynonymInstances #-}
{-| Re-export of the cover subsystem: the 'Cover' type, minimisation\/expansion and
transition-path machinery, and the on\/off\/undef cover extraction. -}
module Data.Logic.Cover
  (module Data.Logic.Cover.Core,
   module Data.Logic.Cover.Minimization,
   module Data.Logic.Cover.Expression
  ) where

import Data.Logic.Cover.Core
import Data.Logic.Cover.Minimization
import Data.Logic.Cover.Expression
