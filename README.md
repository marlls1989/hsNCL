# hsNCL

A Haskell toolset for **asynchronous (NULL Convention Logic / NCL) standard-cell
library development**. At its core is a three-valued (tri-state) Boolean engine; on
top of it sit executables that read a YAML cell-library description and emit the
artifacts a commercial EDA flow needs — Cadence Liberate characterisation templates,
Verilog behavioural models, transition-arc stimulus, and Tcl classification lists.

hsNCL is one of the five repositories of the **Pulsar** ecosystem for designing QDI
(quasi-delay-insensitive) asynchronous circuits. Its `genSDDSTables` output feeds the
`restricted-pulsar` synthesis flow's `fixnetlist.tcl`.

## The pipeline

```
                 +-----------------------------------------------+
   lib.yaml ---> |   tri-state Boolean engine (Data.Logic)       |
  (cell lib)     |   expressions  <->  covers  (ON/OFF/UNDEF)    |
                 +-----------------------------------------------+
                 |   cell data model (Circuit.NCLCell)           |
                 +-----------------------------------------------+
                        |          |           |            |
                        v          v           v            v
                  Liberate    Verilog      arc stimulus   Tcl lists
                  template    UDP models   (Liberate/GEXT) (ncl/nclp)
```

The central abstraction is that every Boolean function is **three-valued**: it has an
ON set, an OFF set, and an UNDEFINED (don't-care) set. NCL cells legitimately leave
outputs undefined for some input combinations, so all three regions are tracked
explicitly throughout.

## Module map

### Logic engine — `src/Data/Logic/`

| Module | Role |
|--------|------|
| `TriState.hs` | `TriStateLogic = Maybe Bool` (`Nothing` = undefined) and the three-valued `Bits`/`FiniteBits (Maybe b)` instances that make the whole engine tri-state. |
| `Expression/Core.hs` | The `LogicExpression` class (`evalLE`/`variables`/`defineVar`/`simplify`), the NNF/DNF/CNF subclasses, and the `VarMap`/`VarSet`/`Minterm`/`Minterms` type synonyms. |
| `Expression/BoolExpr.hs` | The `BoolExpr` expression type with a smart-constructor `Bits` instance, NNF/DNF/CNF rewriting, and Verilog/JSON conversion. |
| `Expression/Lex.x`, `Parser.y` | Alex/Happy lexer and parser for the `a*b+!c` surface syntax (`parseBoolExpr`, `FromJSON BoolExpr`). |
| `Cover/Core.hs` | The `Cover` type (cubes + variable set), the `ToCover` class, `Unateness`, `isCoveredBy`, `mergeCovers`. |
| `Cover/Expression.hs` | `onCover`/`offCover`/`undefCover` (and `min*` variants) — extract the three tri-state regions of an expression. |
| `Cover/Minimization.hs` | Brute-force Quine–McCluskey `minimizeCover`/`maximizeCover`, `coverDistances`/`coverTransitionsPath` (arc-stimulus paths), and the monotonicity/unateness predicates. |
| `DualRail.hs` | `drExpand` — rewrite a function into NCL dual-rail form (`_t`/`_f` rails). |
| `Data/Logic.hs`, `Cover.hs`, `Expression.hs` | Re-export aggregators. |

British and American spellings coexist as aliases (`minimise`/`minimize`,
`maximise`/`maximize`); both are exported.

### Circuit layer — `src/Circuit/`

| Module | Role |
|--------|------|
| `NCLCell.hs` | The central data model (`NCLLibrary`, `NCLCell`, `OutPin`, `Latch`, …), the YAML `FromJSON`/`ToJSON` format, `cellValidCover`, the `isPinNCL`/`isPinNCLP` classification, and the lowering of cells to Verilog UDP primitives + alias modules. |
| `Adder.hs` | A small ripple-carry-adder demo built from `BoolExpr`. |
| `Netlist.hs` | Incomplete/unused exploratory netlist graph — a candidate for removal. |

## Executables — `app/`

| Executable | Source | Purpose |
|------------|--------|---------|
| `genLiberateTemplate` | `genLiberateTemplate.hs` | From `lib.yaml`, emit a full Liberate flow: `<name>.template.lib`, `<name>_cells.tcl`, `<name>_arcs.tcl`, `<name>.template.v`. |
| `genGEXTSArcs` | `genGEXTArcs.hs` | Emit transition-arc stimulus in GEXT/Sizer format. |
| `genVFunctions` | `genVFunctions.hs` | Fill each output pin's validity (`vfunction`), choosing positive/negative-monotone form by matching the cell name; round-trips YAML → YAML. |
| `genSDDSTables` | `genSDDSTables.hs` | From an NCL and an NCL+ library, emit the Tcl lists (`nclCells`, `nclpCells`, `negativeMonotonePins`) consumed by `restricted-pulsar/scripts/fixnetlist.tcl`. |
| `genAdder` | `genAdder.hs` | Standalone demo: print the dual-rail adder expressions for an N-bit width. |

> The transition-arc generation code is **duplicated** between
> `genLiberateTemplate.hs` and `genGEXTArcs.hs` (the `genVector`/`genTransitionArcs`/
> `genRiseTransition`/`genFallTransition`/prevector helpers). A change to the arc
> logic usually needs to be made in both.

## Build / run / test

Uses [Stack](https://docs.haskellstack.org/) (resolver `lts-22.28`). Two
`extra-deps` are git forks (`verilog`, `liberty`) by the same author —
`stack build` fetches them automatically. `package.yaml` is the source of truth;
`hsNCL.cabal` is generated by hpack (don't edit it by hand). `alex` and `happy`
generate the lexer/parser.

```sh
stack build                                  # build library + all executables
stack test                                   # run the Tasty + golden test suite
stack run genVFunctions -- lib.yaml          # run an executable
stack exec genLiberateTemplate -- lib.yaml   # alternative invocation
stack ghci                                   # REPL with the library loaded
```
