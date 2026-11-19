# chIMP: IMP with probabilistic choice

**chIMP** (**ch**ance **IMP**) extends the IMP language from the module with randomness. It adds probabilistic commands for sampling values, and a list data structure with deterministic statistics operations (length, indexing, mean, median and mode). The motivation is writing programs such as Monte Carlo simulations.

The interpreter is written in Haskell and is split into four modules:

| File | Module | Contents |
|---|---|---|
| `Syntax.hs` | `Syntax` | Abstract syntax types (`AExp`, `BExp`, `LExp`, `Com`, `Loc`, `ListLoc`). |
| `Lexer.hs` | `Lexer` | `Token` type and `lexer :: String -> Either String [Token]`. |
| `Parser.hs` | `Parser` | `parse :: [Token] -> Either String Com` and `parseProgram :: String -> Either String Com`. Both return an error message on failure. |
| `Interpreter.hs` | `Interpreter` | Semantics, `runSeed`, `runIO` and the example programs. |

Programs can be written as plain-text source and parsed with `parseProgram`, or written directly as abstract syntax (Haskell values).

## Setup

You need GHC and the `random` package:

```
cabal install --lib random
```

Then load the interpreter and the parser in GHCi:

```
ghci Interpreter.hs Parser.hs
ghci> :m + *Interpreter *Parser
```

### REPL

`Main.hs` is an interactive REPL. It lexes, parses and runs each line, then shows the variables that the line assigned. The variables stay between lines. Build and start it:

```
ghc -package haskeline -outputdir build -o chimp Main.hs
./chimp
```

```
chimp> x := 5
x = 5
chimp> y := x + 1; Xs := [1,2] ++ [y]
y = 6
Xs = [1,2,6]
chimp> z := 1 // 0
runtime error: divide by zero
```

If a line gives an error, the variables do not change. Press Ctrl-C to stop a program that does not end. Type `:help` for the REPL commands, for example `:state`, `:reset`, `:seed <n>`, `:ast <prog>` and `:load <file>`.

## Language Design

```math
n \in \text{Num} \qquad X \in \text{Loc} \qquad L \in \text{ListLoc}
```

```math
\begin{aligned}
\text{AExp} \ni a &::= n \mid X \mid a+a \mid a-a \mid a \times a \mid a \mathbin{/\!/} a \\
  &\quad\ \mid \text{length}(l) \mid l[a] \mid \text{mean}(l) \mid \text{median}(l) \mid \text{mode}(l) \\[4pt]
\text{BExp} \ni b &::= \text{true} \mid \text{false} \mid a = a \mid a \leq a \mid \lnot b \mid b \land b \mid b \lor b \\[4pt]
\text{LExp} \ni l &::= [\,] \mid L \mid [n,\dots,n] \mid l \mathbin{+\!\!+} [a] \\[4pt]
\text{Com} \ni c &::= \text{skip} \mid X := a \mid L := l \mid c; c \\
  &\quad\ \mid \text{if } b \text{ then } c \text{ else } c \mid \text{while } b \text{ do } c \\
  &\quad\ \mid X := \text{uniform}(a, a) \mid X := \text{choose}(l) \\
  &\quad\ \mid \text{for } X \text{ in } l \text{ do } c \\
  &\quad\ \mid \text{with } a_1 \text{ in } a_2 \text{ do } c \text{ else } c
\end{aligned}
```

`X` is a number location and `L` is a list location. They are separate types in the interpreter (`Loc` and `ListLoc`). Unset locations default to `0` and `[]`.

| Construct | Meaning |
|---|---|
| `a // a` | Integer (floor) division. Dividing by zero is an error. |
| `length(l)` | Number of elements. |
| `l[a]` | Element at index `a` (0-based). Out of range is an error. |
| `mean(l)` | Sum divided by length, rounded down. Empty list is an error. |
| `median(l)` | Middle element of the sorted list. For an even length, the floor of the average of the two middle elements. Empty list is an error. |
| `mode(l)` | Most frequent element, the smallest if tied. Empty list is an error. |
| `l ++ [a]` | Append the value of `a` to the list. |
| `X := uniform(a1, a2)` | Assign a random integer from `a1` to `a2` inclusive, each with equal probability. An empty range is an error. |
| `X := choose(l)` | Assign a randomly selected element of `l`, each position with equal probability. An empty list is an error. |
| `with a1 in a2 do c1 else c2` | Run `c1` with probability `a1/a2`, otherwise run `c2`. Both are evaluated first, and it is an error unless `a2 >= 1` and `0 <= a1 <= a2`. |
| `for X in l do c` | Evaluate `l` once, then for each element in order assign it to `X` and run `c`. Changes `c` makes to the list do not affect the iteration, and `X` keeps the last element afterwards. |

Probabilistic operations are commands, not expressions, so arithmetic expressions stay deterministic.

### Concrete syntax

Source programs use ASCII symbols for the operators: `*` for ×, `<=` for ≤, `!` for ¬, `and` for ∧ and `or` for ∨. The table gives the precedence, from the lowest to the highest:

| Level | Source syntax | Notes |
|---|---|---|
| Sequence | `c; c` | Right-associative, the same as ``infixr 1 `CSeq` `` |
| Command | `skip`, `x := a`, `L := l`, `if b then c else c`, `while b do c`, `for x in l do c`, `with a in a do c else c`, `x := uniform(a, a)`, `x := choose(l)` | Each body is one command. Put a sequence in parentheses: `while b do (c1; c2)` |
| Boolean | `b or b`, then `b and b`, then `!b` | `!` binds more tightly than `and`, so `!b1 and b2` is `(!b1) and b2` |
| Comparison | `a = a`, `a <= a` | Not associative |
| Arithmetic | `a + a`, `a - a`, then `a * a`, `a // a` | Left-associative |
| List | `l ++ [a]` | Left-associative |
| Atom | `n`, `x`, `(a)`, `length(l)`, `mean(l)`, `median(l)`, `mode(l)`, `l[a]`, `true`, `false`, `(b)`, `[]`, `L`, `[n, ..., n]` | A list literal contains only numbers. Use `l ++ [a]` to add the value of an expression |

A number location starts with a lower-case letter (`x`) and a list location starts with an upper-case letter (`Xs`). Keywords such as `length` and `while` cannot be location names. Number literals cannot be negative: write `0 - 5` for −5.

The formal small-step semantics are in the project report. The interpreter implements the big-step result of those rules. `evalAExp`, `evalBExp` and `evalLExp` return the final value of an expression, and `execCom` returns the final state. The rule names (`DIV`, `MEAN`, `IDX`, `UNIFORM`, `CHOOSE`, and so on) appear as comments next to the matching equations. Where the semantics gives a distribution over outcomes, `execCom` samples one outcome using a `StdGen` that is passed through execution.

## Running programs

The abstract syntax constructors are `ANum`, `ALoc`, `APlus`, `ASub`, `AMult`, `ADiv`, `AListLength`, `AListElem`, `AListMean`, `AListMedian`, `AListMode` (arithmetic), `BTrue`, `BFalse`, `BEq`, `BLeq`, `BNot`, `BAnd`, `BOr` (boolean), `LEmpty`, `LLoc`, `LVal`, `LAppend` (lists), and `CSkip`, `CAssignNum`, `CAssignList`, `CSeq`, `CIf`, `CWhile`, `CUniform`, `CChoose`, `CFor`, `CWith` (commands). `CSeq` can be written infix: ``c1 `CSeq` c2``.

Two helpers run a command from the initial state `s0`:

- `runSeed :: Int -> Com -> State` runs with a fixed seed, so the same seed always gives the same result.
- `runIO :: Com -> IO State` runs with a fresh random generator each time.

A state is a pair of lookup functions: `fst st` reads number locations and `snd st` reads list locations.

```haskell
ghci> st = runSeed 10 exampleProgram4
ghci> (fst st (Loc "sum"), snd st (ListLoc "xs"))
(4960,[942,533,979,879,140,143,940,149,6,249])

ghci> st <- runIO exampleProgram4
ghci> (fst st (Loc "sum"), snd st (ListLoc "xs"))
(6341,[819,557,704,835,683,838,415,621,4,865])
```

Each `Loc`/`ListLoc` is wrapped around a string name, so `fst st (Loc "sum")` reads the number location `sum`.

To run plain-text source, parse it first:

```haskell
ghci> Right p = parseProgram "rolls := 10000; hits := 0; while !rolls = 0 do (rolls := rolls - 1; with 1 in 6 do hits := hits + 1 else skip)"
ghci> p == exampleProgram5
True
ghci> fst (runSeed 1 p) (Loc "hits")
1666
```

See [Concrete syntax](#concrete-syntax) for the rules of the source text.

## Example programs

| Name | Description |
|---|---|
| `exampleProgram1` | Factorial of 5 (result in `Loc "n"` and `Loc "acc"`). |
| `exampleProgram2` | Factorial of 5, also recording each intermediate product in `ListLoc "steps"`. |
| `exampleProgram3` | One random number in `0..1000` in `Loc "r"`. |
| `exampleProgram4` | Generates a list of 10 random numbers in `0..1000` in `ListLoc "xs"`, then sums it with a `for` loop into `Loc "sum"`. |
| `exampleProgram5` | Probabilistic branch: a `with 1 in 6` event is rolled 10000 times, and the number of hits (about 1667) is in `Loc "hits"`. |

### Source files

The `examples/` directory contains programs in the concrete syntax. Each program puts its main result in `result`. The simulator is different: it puts its statistics in `resultsMean`, `resultsMedian` and `resultsMode`.

| File | Description | Result |
|---|---|---|
| `add.chimp` | Adds `m = 20` and `n = 40`. | `result = 60` |
| `div.chimp` | Divides `n = 21` by 2 with integer division. | `result = 10` |
| `factorial.chimp` | Calculates the factorial of `n = 5` with a `while` loop. | `result = 120` |
| `fibonacci.chimp` | Calculates the Fibonacci number at position `n = 8`. Position 0 is 0 and position 1 is 1. | `result = 21` |
| `portfolio_growth_simulator.chimp` | Monte Carlo simulation of an investment of 10000 for 30 years. Each year, the program samples a growth rate from −10% to 20% with `uniform`. The program does 500 trials and keeps each final balance in `Results`. | `resultsMean`, `resultsMedian` and `resultsMode` of `Results`. The values change with the seed. |

To run a file, use `:load` in the REPL. Set a seed first if you want the same result each time:

```
chimp> :seed 1
chimp> :load examples/factorial.chimp
n = 5
result = 120
ctr = 0
```

With seed 1, the simulator gives `resultsMean = 42879` and `resultsMedian = 37145`.
