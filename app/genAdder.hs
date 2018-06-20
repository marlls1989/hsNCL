import           Circuit.Adder
import           Control.Arrow
import           Data.Logic
import qualified Language.Verilog   as V
import           System.Environment

vars :: Int -> [(BoolExpr, BoolExpr)]
vars i = map (var "a" &&& var "b") $ reverse [0..(i-1)] where
  var name num = Var $ name ++ show num

main = do
  args <- getArgs
  let sums = map simplify . sumBoolExpr . vars . read $ head args
  putStrLn "//True Rail Expressions:"
  putStrLn $ unlines $
    map (show . drExpand) sums
  putStrLn "//False Rail Expressions:"
  putStrLn $ unlines $
    map (show . drExpand . minimiseCover . complement) sums
