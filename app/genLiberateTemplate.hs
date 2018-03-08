import System.IO
import System.Environment

import Data.List

import Data.NCLCell
import Data.Logic

import Data.Yaml
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Map (Map)
import qualified Data.Map as Map

main = do
  [inF] <- getArgs
  yaml <- decodeFileEither inF
  case yaml of
    Left err -> do
      errorWithoutStackTrace $ prettyPrintParseException err
    Right result -> do
      putStr $ genTemplate result

genTemplate :: NCLLibrary -> String
genTemplate NCLLibrary{cells=cells, charTemplates=charTemplates} =
  (unlines $ genCharTemplate <$> Map.toList charTemplates) ++
  (unlines $ genCell <$> Map.elems cells)

genCharTemplate :: (String, CharTemplate) -> String
genCharTemplate (name, CharTemplate{slew=slew, load=load}) =
  "define_template -type delay \\\n" ++
  "\t-index_1 {" ++ (unwords $ show <$> slew) ++ "} \\\n" ++
  "\t-index_2 {" ++ (unwords $ show <$> load) ++ "} \\\n" ++
  "\tdelay_template_" ++ name
  ++ "\n\n" ++
  "define_template -type power \\\n" ++
  "\t-index_1 {" ++ (unwords $ show <$> slew) ++ "} \\\n" ++
  "\t-index_2 {" ++ (unwords $ show <$> load) ++ "} \\\n" ++
  "\tpower_template_" ++ name ++ "\n"

genCell :: NCLCell -> String
genCell NCLCell{aliases=aliases, inPins=inPins, outPins=outPins} =
  intercalate "\n" $ (genCellAlias inPins outPins <$> Map.toList aliases) ++
  (concatMap (genDynamicArcs inPins outPins cellName) arcs) ++
  genStaticArcs inPins outPins cellName
  where
    cellName = Map.keys aliases
    arcs = Set.elems . Set.cartesianProduct inPins $ Map.keysSet outPins

genCellAlias :: Set String -> Map String BoolExpr -> (String, CellAlias)
             -> String
genCellAlias inPins outPins (name, CellAlias{charTemplate=(Just charTemplate)}) = let
  pins = unwords $ Set.elems inPins ++ Map.keys outPins
  inPins' = unwords $ Set.elems inPins
  outPins' = unwords $ Map.keys outPins
  in "define_cell -type uda \\\n" ++
      "\t-input {" ++ inPins' ++ "} \\\n" ++
      "\t-output {" ++ outPins' ++ "} \\\n" ++
--    "\t-async {" ++ pins ++ "} \\\n" ++
      "\t-pinlist {" ++ pins ++ "} \\\n" ++
      "\t-delay delay_template_" ++ charTemplate ++ " \\\n" ++
      "\t-power power_template_" ++ charTemplate ++ " \\\n" ++
      "\t" ++ name ++ "\n"

genVector :: [String] -> [String] -> Minterm -> String
genVector vars related minterm =  unwords $ showArcVar <$> vars where
  showArcVar v = case Map.lookup v minterm of
    Nothing -> "X"
    Just True -> if v `elem` related then "R" else "1"
    Just False -> if v `elem` related then "F" else "0"

filterMinterms, filterMinterms' :: String -> Cover -> Minterms
filterMinterms  related = Set.filter (related `Map.member`)    . getMinterms
filterMinterms' related = Set.filter (related `Map.notMember`) . getMinterms

genStaticArcs :: VarSet -> Map String BoolExpr -> [String] -> [String]
genStaticArcs inPins outPins cellName =
  ["define_leakage \\\n" ++
   "\t-when \"" ++ (staticWhen cover) ++ "\" \\\n" ++
   "\t{ " ++ (intercalate " \\\n\t  " cellName) ++ " }\n"
  | cover <- defined ++ undefined]
  where
    (limbo, defined) = partition ((Nothing ==) . evalLE combinedExprs) $ stimuli inPins
    undefined = let
      pins x = map fst $ filter ((Nothing ==) . (`evalLE` x). snd) $ Map.toList outPins
      newExp x = concat [[ Map.insert pin True  x
                         , Map.insert pin False x]
                        | pin <- pins x]
      in concatMap newExp limbo
    combinedExprs = foldr (.|.) (Not T) $ Map.elems outPins
    staticWhen m = let
      vars = Map.keysSet m
      cover = Cover vars $ Set.singleton m
      in show $ (fromCover cover :: BoolExpr)

genDynamicArcs, genTransitionArcs, genHiddenArcs ::
  VarSet -> Map String BoolExpr -> [String] -> (String, String) -> [String]

genDynamicArcs inPins outPins cellName arc =
  genTransitionArcs inPins outPins cellName arc ++ genHiddenArcs inPins outPins cellName arc

genTransitionArcs inPins outPins cellName (inPin, outPin) =
  ["define_arc \\\n" ++
   "\t-pinlist {" ++ (unwords pins) ++ "} \\\n" ++
   "\t-vector {" ++ (genVector' cover) ++ "} \\\n" ++
   "\t-related_pin " ++ inPin ++ " \\\n" ++
   "\t-pin " ++ outPin ++ " \\\n" ++
   "\t{ " ++ (intercalate " \\\n\t  " cellName) ++ " }\n"
  | cover <- onCover' ++ offCover']
  where
    pins = Set.elems inPins ++ Map.keys outPins
    outPinExp = (outPins Map.! outPin)

    onCover'  = Map.insert outPin True <$>
      (Set.elems . filterMinterms inPin $ minOnCover outPinExp inPins)

    offCover' = Map.insert outPin False <$>
      (Set.elems . filterMinterms inPin $ minOffCover outPinExp inPins)

    genVector' = genVector pins [inPin, outPin]

genHiddenArcs inPins outPins cellName (inPin, outPin) =
    ["define_arc -type hidden \\\n" ++
     "\t-pinlist {" ++ (unwords pins) ++ "} \\\n" ++
     "\t-vector {" ++ (genVector' cover) ++ "} \\\n" ++
     "\t-when \"" ++ (hiddenWhen cover) ++ "\" \\\n" ++
     "\t-pin " ++ inPin ++ " \\\n" ++
     "\t{ " ++ (intercalate " \\\n\t  " cellName) ++ " }\n"
    | cover <- hiddenCover']
  where
    pins = Set.elems inPins ++ Map.keys outPins
    outPinExp = (outPins Map.! outPin)
    genVector' = genVector pins [inPin, outPin]

    hiddenWhen m = let
      minterm = Map.delete inPin m
      vars = Map.keysSet minterm
      cover = Cover vars $ Set.singleton minterm
      in show $ (fromCover cover :: BoolExpr)

    undefCover' = minUndefCover outPinExp inPins

    hiddenCover' = concatMap (\x -> [Map.insert inPin True  x,
                                     Map.insert inPin False x]) .
                   Set.elems $ filterMinterms' inPin undefCover'
