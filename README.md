# artificial-network

A small Haskell command-line program that, given a description of an
insurance network and an integer input, computes the **smallest set of
insurers whose contributions sum to exactly 100%** under that input.

The problem and grammar are taken from the take-home brief.

## Grammar

```
<lines>           ::= <line> | <line> "\n" <lines>
<line>            ::= <insurer-id> ":" <percent> <optional-exprs>
<optional-exprs>  ::= "" | "if" <exprs>
<exprs>           ::= <expr> | <expr> "and" <exprs>
<expr>            ::= <lesser-than> | <greater-than> | <equals> | <insurer-id>
<lesser-than>     ::= "<" <integer>
<greater-than>    ::= ">" <integer>
<equals>          ::= "=" <integer>
<insurer-id>      ::= "I" <integer>
<percent>         ::= <integer> "%"
```

A condition that is an `<insurer-id>` is satisfied only when that insurer
itself contributes — i.e. when it is also in the chosen subset.

## Building and running

The project uses `cabal` (≥ 3.0).

```sh
cabal build
cabal run artificial-network -- examples/example.network 3
# prints: [1, 2]

cabal run artificial-network -- examples/example.network 6
# prints: [1, 3, 6]
```

If a network has no subset summing to exactly 100%, the program prints
`[]`.

## Testing

```sh
cabal test
```

The test suite covers the parser (each grammar production, plus a number
of malformed inputs) and the solver (the worked examples from the brief,
input-condition edge cases, dependency cycles, the empty-network case,
and 0% insurers required only for closure).

## Layout

```
src/ArtificialNetwork/Types.hs    -- data types
src/ArtificialNetwork/Parser.hs   -- megaparsec parser for the grammar
src/ArtificialNetwork/Solver.hs   -- search for a minimum closed subset
app/Main.hs                       -- command-line entry point
test/                             -- hspec tests
examples/example.network          -- the network from the task description
```

## How the solver works

1. **Filter by input.** Any insurer whose input-only conditions
   (`<`, `>`, `=`) are not satisfied for the given input is dropped — it
   can never appear in a valid subset.
2. **Prune unreachable dependencies.** Iteratively drop any insurer that
   names a dependency that is itself no longer available. Repeated until a
   fixed point. This is purely an optimisation — the final closure check
   would catch these cases anyway — but it keeps the search space small.
3. **Enumerate by increasing size.** For `k = 1, 2, …`, search for a
   subset of exactly `k` insurers from the remaining pool whose
   percentages sum to 100 and that is **closed** (every `DependsOn` target
   is also in the subset). The first match is returned. Because the outer
   loop is monotonic in `k`, the result is minimal.

The inner search is a depth-first walk over the pool with two pruning
guards: skip an insurer whose percentage would overshoot the remaining
budget, and abandon a branch where the remaining pool is too small to
reach the required size.

The closure check is applied at the leaf rather than incrementally, so
that mutually-dependent insurers (e.g. `I1` requires `I2`, `I2` requires
`I1`) are still recognised as a valid pair when both are present.
