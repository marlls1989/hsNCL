import System.IO
import System.Environment

import Data.List
import Data.NCLCell
import Data.Logic.Expression
import Language.Verilog

import Data.Yaml
import Data.Map (Map)
import qualified Data.Map as Map

header :: String -> [String] -> String
header name authors =
  "///////////////////////////////////////////////////////////////////////////////\n\
  \//    ___     ____   ____   ______        _____\n\
  \//   / _ \\   /  __\\ /  __\\ /  ___/_ __   /  _  \\\n\
  \//  / /_\\ \\  \\  \\  /  /   /  /_  / '_ \\ /  / / /\n\
  \// /   _   \\__\\  \\|  /___/  /__ / / / //  /_/ /\n\
  \// \\__/ \\__/\\____/|_____/_____//_/ /_//______/\n\
  \///////////////////////////////////////////////////////////////////////////////\n\
  \///////////////////////////////////////////////////////////////////////////////\n\
  \// Asynchronous Standard Cells Enabling n-Designs\n\
  \// Library name: " ++ name ++"\n\
  \// Behavioral module definitions generated using hsNCL-genVerilogLib\n\
  \// Authors:\n" ++ unlines (("// " ++) <$> authors) ++
  "///////////////////////////////////////////////////////////////////////////////\n\
  \///////////////////////////////////////////////////////////////////////////////\n\
  \\n`timescale 1ns/10ps\n\n"


generateLibVerilog :: NCLLibrary -> String
generateLibVerilog (NCLLibrary {cells=cells,authors=authors,name=name}) = (header name authors) ++
  (intercalate "\n" $ show <$> (concat $ toVerilogModuleList <$> Map.toList cells))

main = do
  [inF] <- getArgs
  yaml <- decodeFileEither inF
  case yaml of
    Left err -> do
      errorWithoutStackTrace $ prettyPrintParseException err
    Right result -> do
      putStr $ generateLibVerilog result
