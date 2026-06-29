module Main (main) where

import           Control.Exception          (SomeException, evaluate, try)
import qualified Data.ByteString.Lazy.Char8 as BL
import qualified Data.Map                   as Map
import qualified Data.Set                   as Set
import           Data.Yaml                  (decodeEither', decodeFileEither,
                                             encode)

import           Circuit.Adder              (sumBoolExpr)
import           Circuit.NCLCell
import           Data.Logic
import qualified Language.Verilog           as V

import           Test.Tasty
import           Test.Tasty.Golden          (goldenVsString)
import           Test.Tasty.HUnit
import qualified Test.Tasty.QuickCheck      as QC

fixturePath :: FilePath
fixturePath = "test/fixtures/testlib.yaml"

-- | Parse a Boolean-function string the way the YAML library format does.
be :: String -> BoolExpr
be = either (error . ("parseBoolExpr: " ++)) id . parseBoolExpr

vars :: [String] -> VarSet
vars = Set.fromList

loadLib :: IO NCLLibrary
loadLib = do
  r <- decodeFileEither fixturePath
  case r of
    Left e  -> assertFailure ("YAML decode failed: " ++ show e)
    Right l -> pure l

main :: IO ()
main = defaultMain $ testGroup "hsncl"
  [ triStateTests
  , dualRailTests
  , minimizationTests
  , monotonicityTests
  , nclCellTests
  , verilogGenTests
  , adderGolden
  ]

--------------------------------------------------------------------------------
-- Three-valued (tri-state) logic — the central NCL abstraction.
-- TriStateLogic = Maybe Bool; Bool is not Bits, so the laws are exercised over
-- Maybe Int (Nothing = undefined / don't-care).
--------------------------------------------------------------------------------

triStateTests :: TestTree
triStateTests = testGroup "tri-state Bits"
  [ testCase "undefined AND 0 is absorbing -> 0" $
      (Nothing :: Maybe Int) .&. Just 0 @?= Just 0
  , testCase "undefined AND nonzero -> undefined" $
      (Nothing :: Maybe Int) .&. Just 5 @?= Nothing
  , testCase "undefined OR 0 -> undefined" $
      (Nothing :: Maybe Int) .|. Just 0 @?= Nothing
  , testCase "undefined OR nonzero is absorbing -> value" $
      (Nothing :: Maybe Int) .|. Just 5 @?= Just 5
  , testCase "complement of undefined is undefined" $
      complement (Nothing :: Maybe Int) @?= Nothing
  , testCase "defined AND is bitwise" $
      (Just 6 :: Maybe Int) .&. Just 3 @?= Just 2
  ]

--------------------------------------------------------------------------------
-- Dual-rail expansion: _t / _f rail renaming (the NCL encoding contract).
--------------------------------------------------------------------------------

dualRailTests :: TestTree
dualRailTests = testGroup "dual-rail drExpand"
  [ testCase "positive literal -> _t rail" $
      drExpand (be "a") @?= Var "a_t"
  , testCase "negated literal -> _f rail" $
      drExpand (be "~a") @?= Var "a_f"
  , testCase "expansion only mentions _t/_f rails of the inputs" $ do
      let e = drExpand (be "a*b + ~a*c")
          vs = exprVars e
      assertBool ("rail vars were " ++ show (Set.toList vs))
        (vs `Set.isSubsetOf` vars ["a_t","a_f","b_t","b_f","c_t","c_f"])
  ]
  where
    exprVars = Set.fromList . go
    go (Var v)     = [v]
    go T           = []
    go (Not e)     = go e
    go (And _ s)   = concatMap go (Set.toList s)
    go (Or _ s)    = concatMap go (Set.toList s)

--------------------------------------------------------------------------------
-- Cover minimisation (Quine-McCluskey-style).
--------------------------------------------------------------------------------

minimizationTests :: TestTree
minimizationTests = testGroup "cover minimisation"
  [ testCase "minimiseCover is idempotent" $
      let c = onCover (be "a*b + a*~b") (vars ["a","b"])
      in assertBool "idempotent" (minimiseCover (minimiseCover c) == minimiseCover c)

  , testCase "minimisation preserves the ON-set (original is covered)" $
      let c = onCover (be "a*b + a*~b") (vars ["a","b"])
      in assertBool "original isCoveredBy minimised" (c `isCoveredBy` minimiseCover c)

  , testCase "a*b + a*~b minimises to the single literal a" $
      let c   = onCover (be "a*b + a*~b") (vars ["a","b"])
          ref = onCover (be "a")          (vars ["a"])
      in assertBool "minimised == cover of a"
           (getMinterms (minimiseCover c) == getMinterms ref)
  ]

--------------------------------------------------------------------------------
-- Monotonicity / unateness predicates.
--------------------------------------------------------------------------------

monotonicityTests :: TestTree
monotonicityTests = testGroup "monotonicity"
  [ testCase "a*b is positive monotone and unate" $ do
      let c = onCover (be "a*b") (vars ["a","b"])
      isPositiveMonotone c @?= True
      isUnate c            @?= True
  , testCase "~a*~b is negative monotone" $ do
      let c = onCover (be "~a*~b") (vars ["a","b"])
      isNegativeMonotone c @?= True
  , testCase "xor (a*~b + ~a*b) is not unate" $ do
      let c = onCover (be "a*~b + ~a*b") (vars ["a","b"])
      isUnate c @?= False
  ]

--------------------------------------------------------------------------------
-- NCLCell model: YAML load, roundtrip, and pin/cell predicates.
--------------------------------------------------------------------------------

nclCellTests :: TestTree
nclCellTests = testGroup "NCLCell"
  [ testCase "library name and cell count" $ do
      lib <- loadLib
      name lib @?= "TESTLIB"
      assertBool "has the expected cells" (Map.member "ACELEM11" (cells lib))
      assertBool "has all six cells" (Map.size (cells lib) == 6)

  , testCase "ACELEM11 input pins parsed from YAML" $ do
      lib <- loadLib
      let c = cells lib Map.! "ACELEM11"
      inPins c @?= Set.fromList ["C","M","P"]

  , testCase "YAML encode/decode roundtrip is idempotent" $ do
      lib <- loadLib
      case decodeEither' (encode lib) of
        Left e    -> assertFailure ("re-decode failed: " ++ show e)
        Right lib' -> assertBool "roundtripped library equals original" (lib' == lib)

  , testCase "ACELEM11 Q pin is positive monotone (all literals positive)" $ do
      lib <- loadLib
      let pin = outPins (cells lib Map.! "ACELEM11") Map.! "Q"
      isPinPositiveMonotone pin @?= True
      isPinNegativeMonotone pin @?= False

  , testCase "pin NCL/NCL+ classification is total (no crash)" $ do
      lib <- loadLib
      let pin = outPins (cells lib Map.! "ACELEM11") Map.! "Q"
      -- force the Maybe Bool result; we only assert it evaluates
      isPinNCL pin `seq` isPinNCLP pin `seq` pure ()

  , testCase "cellValidCover and cellAsyncPins evaluate" $ do
      lib <- loadLib
      let c = cells lib Map.! "ACELEM11"
      assertBool "valid cover non-empty" (not (Set.null (getMinterms (cellValidCover c))))
      Set.size (cellAsyncPins c) `seq` pure ()
  ]

--------------------------------------------------------------------------------
-- Verilog generation (the edited ToVerilogModule path).
-- The whole testlib library lowers to UDP/celldefine modules cleanly — golden
-- the full output. This is the direct regression net on NCLCell.hs.
-- Generate/update with:  stack test --test-arguments=--accept
--------------------------------------------------------------------------------

verilogGenTests :: TestTree
verilogGenTests = testGroup "verilog generation"
  [ goldenVsString "cell UDP/celldefine modules" "test/golden/cells.template.v" $ do
      lib <- loadLib
      let allCells = Map.toAscList (cells lib)
          out      = concatMap (\nc -> concatMap show (V.toVerilogModuleList nc)) allCells
      pure (BL.pack out)

  , testCase "every cell lowers to non-empty Verilog without crashing" $ do
      lib <- loadLib
      let perCell :: (String, NCLCell) -> IO (Either SomeException Int)
          perCell (n, c) =
            try (evaluate (length (concatMap show (V.toVerilogModuleList (n, c)))))
      results <- mapM perCell (Map.toAscList (cells lib))
      let failures = [ e | Left e <- results ]
      assertBool ("cells crashed during Verilog generation: " ++ show failures)
                 (null failures)
      assertBool "all cells produced non-empty Verilog"
                 (and [ n > 0 | Right n <- results ])
  ]

--------------------------------------------------------------------------------
-- genAdder logic golden (dual-rail adder expressions).
--------------------------------------------------------------------------------

adderGolden :: TestTree
adderGolden = testGroup "adder"
  [ goldenVsString "2-bit dual-rail sum expressions" "test/golden/adder2.txt" $ do
      let vs   = [ (Var ("a" ++ show i), Var ("b" ++ show i)) | i <- reverse [0 .. 1 :: Int] ]
          sums = map simplify (sumBoolExpr vs)
      pure (BL.pack (unlines (map (show . drExpand) sums)))
  ]
