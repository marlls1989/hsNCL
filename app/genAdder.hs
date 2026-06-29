{-| @genAdder@ — standalone demo that prints the dual-rail expressions of an N-bit
ripple-carry adder.

Usage: @genAdder N@. Builds the per-bit sum functions over inputs @a0..a(N-1)@ /
@b0..b(N-1)@, then prints their dual-rail ('drExpand') true-rail and false-rail
expressions. Illustrates the "Circuit.Adder" + 'drExpand' pipeline; not part of the
library-development flow. -}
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
