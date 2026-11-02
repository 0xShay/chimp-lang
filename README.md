# chIMP: IMP with probabilistic choice

**chIMP** (**ch**ance **IMP**) extends the IMP language from the module with randomness. It adds probabilistic commands for sampling values, and a list data structure with deterministic statistics operations (length, indexing, mean, median and mode). The motivation is writing programs such as Monte Carlo simulations.

The interpreter is written in Haskell and lives in `interpreter.hs`. Programs are currently written directly as abstract syntax (Haskell values); there is no parser yet.

## Setup

You need GHC and the `random` package:

```
cabal install --lib random
```

Then load the interpreter in GHCi:

```
ghci interpreter.hs
```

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
  &\quad\ \mid \text{for } X \text{ in } l \text{ do } c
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
| `for X in l do c` | Evaluate `l` once, then for each element in order assign it to `X` and run `c`. Changes `c` makes to the list do not affect the iteration, and `X` keeps the last element afterwards. |

Probabilistic operations are commands, not expressions, so arithmetic expressions stay deterministic.

The formal small-step semantics are in the project report. The interpreter implements the big-step result of those rules. `evalAExp`, `evalBExp` and `evalLExp` return the final value of an expression, and `execCom` returns the final state. The rule names (`DIV`, `MEAN`, `IDX`, `UNIFORM`, `CHOOSE`, and so on) appear as comments next to the matching equations. Where the semantics gives a distribution over outcomes, `execCom` samples one outcome using a `StdGen` that is passed through execution.

## Running programs

The abstract syntax constructors are `ANum`, `ALoc`, `APlus`, `ASub`, `AMult`, `ADiv`, `AListLength`, `AListElem`, `AListMean`, `AListMedian`, `AListMode` (arithmetic), `BTrue`, `BFalse`, `BEq`, `BLeq`, `BNot`, `BAnd`, `BOr` (boolean), `LEmpty`, `LLoc`, `LVal`, `LAppend` (lists), and `CSkip`, `CAssignNum`, `CAssignList`, `CSeq`, `CIf`, `CWhile`, `CUniform`, `CChoose`, `CFor` (commands). `CSeq` can be written infix: ``c1 `CSeq` c2``.

Two helpers run a command from the initial state `s0`:

- `runSeed :: Int -> Com -> State` runs with a fixed seed, so the same seed always gives the same result.
- `runIO :: Com -> IO State` runs with a fresh random generator each time.

A state is a pair of lookup functions: `fst st` reads number locations and `snd st` reads list locations.

```haskell
ghci> st = runSeed 10 exampleProgram4
ghci> snd st (ListLoc 0)
[942,533,979,879,140,143,940,149,6,249]

ghci> st <- runIO exampleProgram4
ghci> snd st (ListLoc 0)
[577,608,368,199,739,54,956,953,536,741]
```

Each `Loc`/`ListLoc` is wrapped around an integer, so `fst st (Loc 0)` reads the number location `0`.

## Example programs

| Name | Description |
|---|---|
| `exampleProgram1` | Factorial of 5 (result in `Loc 0` and `Loc 1`). |
| `exampleProgram2` | Factorial of 5, also recording each intermediate product in `ListLoc 1`. |
| `exampleProgram3` | One random number in `0..1000` in `Loc 0`. |
| `exampleProgram4` | A list of 10 random numbers in `0..1000` in `ListLoc 0`. |
| `exampleProgram5` | Sums a list with a `for` loop (result `31` in `Loc 0`). |

## Status

Still to do: a parser for plain-text source, more example programs (addition, half, Fibonacci, a coin flip) and a Monte Carlo investment simulation.
