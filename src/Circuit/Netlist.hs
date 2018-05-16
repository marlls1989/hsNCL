module Circuit.Netlist
  (CircuitNode(..))
where

import Data.Logic
import Circuit.NCLCell
import Data.Map (Map)
import qualified Data.Map as Map

import Algebra.Graph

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
  CellPin{} -> isPinSequential $ outPin node
  UnmapedFunction{} -> False
