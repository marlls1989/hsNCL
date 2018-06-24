import           Circuit.Adder
import           Control.Arrow
import           Data.Logic
import           Formatting
import qualified Language.Verilog   as V
import           System.Environment
import           Text.Printf

vars :: Int -> [(BoolExpr, BoolExpr)]
vars i = map (var "a" &&& var "b") $ reverse [0..(i-1)] where
  var name = Var . sformat (string % int) name

main = do
  args <- getArgs
  let sums = reverse . map simplify . sumBoolExpr . vars . read $ head args
  putStrLn "// Sum True Rail Expressions:"
  putStrLn $ unlines $
    map (\(x, y) -> printf "s%d_t = %s" y . show $ drExpand x) $ zip sums ([0..] :: [Int])
  putStrLn "// Sum False Rail Expressions:"
  putStrLn . unlines .
    map (\(x, y) -> printf "s%d_f = %s" y . show  . drExpand . simplify $ complement x) $ zip sums ([0..] :: [Int])
