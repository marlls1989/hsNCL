import System.IO
import System.Environment

import Text.Regex.TDFA

import qualified Data.ByteString as B

import Data.NCLCell
import Data.Logic

import Data.Yaml

import Data.List
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Map (Map)
import qualified Data.Map as Map

main = do
  [inF] <- getArgs
  yaml <- decodeFileEither inF
  case yaml of
    Left err ->
      errorWithoutStackTrace $ prettyPrintParseException err
    Right lib ->
      B.putStr . encode $ genLibraryVFunctions lib

genLibraryVFunctions :: NCLLibrary -> NCLLibrary
genLibraryVFunctions lib = lib{cells = (Map.mapWithKey genCellVFunction (cells lib))}

genCellVFunction :: String -> NCLCell -> NCLCell
genCellVFunction cellName
  | cellName =~ "INCLP" = genPosVFunction
  | cellName =~ "NCLP" = genNegVFunction
  | cellName =~ "INCL" = genNegVFunction
  | otherwise = genPosVFunction

genPosVFunction :: NCLCell -> NCLCell
genPosVFunction cell = cell{outPins = fixPin <$> (outPins cell)} where
  fixPin pin = fixPin' $ pin {function = simplify $ function pin}
  fixPin' pin
    | isJust $ vfunction pin = pin
    | otherwise = let
        vf = (Just . toBoolExpr . minOnCover (function pin) $ inPins cell)
        in pin {vfunction = vf}

genNegVFunction :: NCLCell -> NCLCell
genNegVFunction cell = cell{outPins = fixPin <$> (outPins cell)} where
  fixPin pin = fixPin' $ pin {function = simplify $ function pin}
  fixPin' pin
    | isJust $ vfunction pin = pin
    | otherwise = let
        vf = toBoolExpr . minimizeCover $ mergeCovers onCover' undefCover' where
          onCover' = onCover (function pin) $ inPins cell
          undefCover' = undefCover (function pin) $ inPins cell
        in pin {vfunction = Just vf}
