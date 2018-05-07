import System.IO
import System.Environment

import qualified Data.ByteString as B

import Data.NCLCell
import Data.Logic

import Data.Yaml

import Data.List
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Map (Map)
import qualified Data.Map as Map

genSDDSTablesTCL :: NCLLibrary -> NCLLibrary -> 

main = do
  [inNCL, inNCLP] <- getArgs
  Just ncl  <- decodeFile inNCL
  Just nclp <- decodeFile inNCLP
  B.putStr $ genSDDSTablesTCL ncl nclp

