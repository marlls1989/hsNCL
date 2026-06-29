-- NOTE: This module is incomplete and currently unused. The 'type Circuit' graph
-- and the node-query helpers (nodeFunction, nodeVFunction, isNodeEndPoint) are not
-- exported and have no callers anywhere in the toolset; only 'CircuitNode' is
-- exported and nothing imports it. It looks like exploratory scaffolding for a
-- mapped-netlist representation that was never finished — a candidate for removal.
{-| Exploratory (incomplete, unused) netlist graph representation. See the NOTE
above: only 'CircuitNode' is exported and nothing in the toolset consumes it. -}
module Circuit.Netlist
  (CircuitNode(..))
where

import Data.Logic
import Circuit.NCLCell
import Data.Map (Map)
import qualified Data.Map as Map

import Algebra.Graph

-- | A node in a (would-be) mapped netlist graph: a primary input port, a driven
--   library-cell output pin, an as-yet-unmapped function node, or a primary output
--   port.
data CircuitNode = InPort { instanceName :: String }
                 | CellPin { instanceName :: String
                           , outPinName :: String
                           , libCell :: String
                           , outPin :: OutPin
                           , pinMap :: VarMap BoolExpr }
                 | UnmapedFunction { instanceName :: String
                                   , outPinName :: String
                                   , pinMap :: VarMap BoolExpr
                                   , unmappedFunction :: BoolExpr }
                 | OutPort { instanceName :: String }

type Circuit = Graph CircuitNode

instance Eq CircuitNode where
  a == b = compare a b == EQ

instance Ord CircuitNode where
  compare (InPort a) (InPort b) = compare a b
  compare InPort{} _ = LT
  compare _ InPort{} = GT
  compare (OutPort a) (OutPort b) = compare a b
  compare OutPort{} _ = GT
  compare _ OutPort{} = LT
  compare a b =
    case compare (instanceName a) (instanceName b) of
      EQ -> compare (outPinName a) (outPinName b)
      a -> a

nodeFunction, nodeVFunction :: CircuitNode -> Maybe BoolExpr

nodeFunction CellPin{ outPin = p
                    , pinMap = m }
  = evalLE (function p) m
nodeFunction UnmapedFunction{ unmappedFunction = f
                            , pinMap = m }
  = evalLE f m
nodeFunction _ = Nothing

nodeVFunction n@CellPin{ outPin = p
                       , pinMap = m }
  = case vfunction p of
      Just f -> evalLE f m
      _      -> nodeFunction n
nodeVFunction n = nodeFunction n

isNodeEndPoint :: CircuitNode -> Bool
isNodeEndPoint node = case node of
  InPort{}  -> True
  OutPort{} -> True
  CellPin{} -> False
  UnmapedFunction{} -> False
