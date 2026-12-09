# chIMP: IMP with probabilistic choice

**chIMP** (**ch**ance **IMP**) is a small imperative language for programs that use randomness, such as Monte Carlo simulations. It extends the classic IMP language with random sampling, probabilistic branches, and lists with built-in statistics.

I designed the language, wrote its formal small-step semantics, and implemented a lexer, parser, interpreter and REPL for it in Haskell.

📄 **[Read the report (PDF)](chIMP.pdf)** - it contains the full grammar, the semantic rules and the design decisions.

## A taste of chIMP

This program simulates an investment of 10000 over 30 years, 500 times. Each year, the growth rate is a random value from −10% to +20%:

```
initial := 10000; years := 30; trials := 500;
Results := [];

while (1 <= trials) do (
  balance := initial;
  y := years;
  while (1 <= y) do (
    rate := uniform(0 - 10, 20);
    balance := (balance * (100 + rate)) // 100;
    y := y - 1
  );
  Results := Results ++ [balance];
  trials := trials - 1
);

avg := mean(Results);
mid := median(Results)
```

```
chimp> :seed 1
chimp> :load examples/portfolio_growth_simulator.chimp
...
resultsMean = 42879
resultsMedian = 37145
```

A probabilistic branch makes a dice experiment one line long:

```
chimp> rolls := 10000; hits := 0; while !rolls = 0 do (rolls := rolls - 1; with 1 in 6 do hits := hits + 1 else skip)
rolls = 0
hits = 1666
```

## What chIMP adds to IMP

| Feature | Syntax | Meaning |
|---|---|---|
| Uniform sampling | `x := uniform(a, b)` | A random integer from `a` to `b`, each value with equal probability |
| Random choice | `x := choose(L)` | A random element of the list `L` |
| Probabilistic branch | `with a in b do c1 else c2` | Run `c1` with probability `a/b`, else run `c2` |
| Lists | `[1, 2, 3]`, `L ++ [x]`, `L[i]`, `length(L)` | A list data type with append and indexing |
| Statistics | `mean(L)`, `median(L)`, `mode(L)` | Deterministic summaries of a list |
| Iteration | `for x in L do c` | Run `c` for each element of `L` |
| Integer division | `a // b` | Floor division |

**A key design decision:** randomness occurs only in *commands*, never in *expressions*. Thus, expression evaluation stays deterministic, and the semantics stay simple. Each probabilistic step in the semantics has a probability label. The interpreter samples one outcome from a seeded random generator, so each run with the same seed gives the same result.

### Grammar

```math
\begin{aligned}
\text{AExp} \ni a &::= n \mid X \mid a+a \mid a-a \mid a \times a \mid a \mathbin{/\!/} a \mid \text{length}(l) \mid l[a] \mid \text{mean}(l) \mid \text{median}(l) \mid \text{mode}(l) \\
\text{BExp} \ni b &::= \text{true} \mid \text{false} \mid a = a \mid a \leq a \mid \lnot b \mid b \land b \mid b \lor b \\
\text{LExp} \ni l &::= [\,] \mid L \mid [n,\dots,n] \mid l \mathbin{+\!\!+} [a] \\
\text{Com} \ni c &::= \text{skip} \mid X := a \mid L := l \mid c; c \mid \text{if } b \text{ then } c \text{ else } c \mid \text{while } b \text{ do } c \\
  &\quad\ \mid X := \text{uniform}(a, a) \mid X := \text{choose}(l) \mid \text{for } X \text{ in } l \text{ do } c \mid \text{with } a \text{ in } a \text{ do } c \text{ else } c
\end{aligned}
```

## How it is built

The pipeline has three stages. Each stage is a Haskell module:

```
source text ──► Lexer ──► Parser ──► Interpreter ──► final state
                tokens     AST        seeded sampling
```

- **`Lexer.hs`** converts the source text into tokens.
- **`Parser.hs`** is a hand-written recursive-descent parser with operator precedence. If the parse fails, it reports the error at the furthest position that it reached.
- **`Interpreter.hs`** evaluates the AST. Each equation has a comment with the name of its rule in the formal semantics (`UNIFORM`, `CHOOSE`, `WITH`, and so on).
- **`Main.hs`** is an interactive REPL (with Haskeline). It has line history, a persistent state, and commands such as `:seed`, `:ast`, `:state` and `:load`.

## Run it

You need GHC with the `random` and `haskeline` packages.

```
cd src
ghc -package haskeline -outputdir build -o chimp Main.hs
./chimp
```

Type `:help` in the REPL to see all commands. The `src/examples/` directory has more programs: factorial, Fibonacci, and the portfolio simulator.
