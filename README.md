# sml-gametree

[![CI](https://github.com/sjqtentacles/sml-gametree/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-gametree/actions/workflows/ci.yml)

A pure Standard ML adversarial game-tree search library: **negamax**, **alpha-beta pruning**, **principal-variation search (NegaScout)**, and **iterative-deepening alpha-beta**, exposed as a functor over a user-supplied `GAME` signature.

No dependencies, no FFI, no threads, no clock, no randomness. All searches are depth-bounded and deterministic — identical results under **MLton** and **Poly/ML**. This is the missing generic search engine for the sjqtentacles SML game ecosystem; `sml-tictactoe`, `sml-connect4`, `sml-checkers`, `sml-othello`, and `sml-mancala` all vendor it.

## Algorithm overview

| Function | Description |
|---|---|
| `negamax` | Plain minimax; exact result; use as a correctness oracle |
| `alphaBeta` | Negamax + alpha-beta pruning; same result, faster |
| `pvs` | Principal-variation search (NegaScout); re-searches non-PV nodes with a zero window |
| `idab` | Iterative-deepening alpha-beta; runs depth 1..N, returns the deepest result |
| `mateSearch` | Deepening alpha-beta that prefers the fastest win and the slowest loss, and reports the distance |
| `bestMove` | The move of `mateSearch`; returns `NONE` if terminal |

## Usage

Implement the `GAME` signature for your game:

```sml
structure MyGame : GAME =
struct
  type state = ...
  type move  = ...
  fun hash     s   = ...   (* int hash; equal states -> same hash *)
  fun moves    s   = ...   (* legal moves; [] = terminal *)
  fun apply    s m = ...   (* non-mutating *)
  fun terminal s   = ...
  fun eval     s   = ...   (* from side-to-move's perspective; + = good *)
end
```

Instantiate the search functor:

```sml
structure MySearch = GameTreeSearch(MyGame)

val (score, bestMove) = MySearch.alphaBeta 6 (~MySearch.INF) MySearch.INF pos
val move = MySearch.bestMove 8 pos
```

## API

```sml
signature GAME =
sig
  type state
  type move
  val hash     : state -> int
  val moves    : state -> move list
  val apply    : state -> move -> state
  val terminal : state -> bool
  val eval     : state -> int          (* from side-to-move POV; + = good *)
end

signature GAME_SEARCH =
sig
  type state
  type move
  val INF       : int
  val negamax   : int -> state -> int * move option
  val alphaBeta : int -> int -> int -> state -> int * move option
  val pvs       : int -> int -> int -> state -> int * move option
  val idab      : int -> state -> int * move option
  val mateSearch : int -> state
                   -> {score : int, plies : int option, move : move option}
  val bestMove  : int -> state -> move option
end

functor GameTreeSearch (G : GAME) : GAME_SEARCH
```

The `eval` convention: at terminal positions the value should typically be
`±INF` (= 1 000 000) to signal a win/loss. Keep non-terminal heuristic
values strictly between `-INF` and `INF`.

`negamax`, `alphaBeta`, `pvs` and `idab` back scores up unchanged, so every
forced win scores `INF` whatever its length, and the first of several equal
moves is returned. `mateSearch` also looks at the distance: it prefers the
fastest win and the slowest loss, and `plies` is the distance to it (`NONE` if
nothing is decided within the depth). `bestMove` returns its move, so it does not
stall in a won game. It is `SOME move` for every non-terminal position that has
a move (the one that holds out longest if every child loses).

`alphaBeta` and `pvs` agree with `negamax` when the result lies strictly inside
the window they are given; `(~INF, INF)` is wide enough when `eval` stays within
`±INF`. `idab` uses an unlimited window. A depth of 0 or less evaluates the
position without searching (`idab`, `mateSearch` and `bestMove` search at least
one ply).

## Running `make example` prints:

```
=== Coin game (take 1 or 2; last to take wins) ===
  n=1  negamax=1000000  best=1
  n=2  negamax=1000000  best=2
  n=3  negamax=-1000000  best=1
  n=4  negamax=1000000  best=1
  n=5  negamax=1000000  best=2
  n=6  negamax=-1000000  best=1
  n=7  negamax=1000000  best=1
  n=8  negamax=1000000  best=2
  n=9  negamax=-1000000  best=1

=== Binary tree game (depth 3) ===
  negamax   score=-3 move=1
  alphaBeta score=-3 move=1
  pvs       score=-3 move=1
  idab      score=-3 move=1
  bestMove        move=1
```

The coin game positions where `n mod 3 = 0` (3, 6, 9) are losing for the
side to move (score = -INF); all four search algorithms return the same
score and move on the fixed tree.

## Build & test

Requires [MLton](http://mlton.org/) and/or [Poly/ML](https://polyml.org/).

```sh
make test        # build + run the suite under MLton
make test-poly   # run the suite under Poly/ML
make all-tests   # both
make example     # build + run the demo
make clean
```

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-gametree
smlpkg sync
```

Reference `lib/github.com/sjqtentacles/sml-gametree/gametree.mlb` from your
own `.mlb` file, or feed `sources.mlb` to `tools/polybuild` (Poly/ML).

## Layout

```
sml.pkg
Makefile
.github/workflows/ci.yml
lib/github.com/sjqtentacles/sml-gametree/
  gametree.sig    GAME and GAME_SEARCH signatures
  gametree.sml    GameTreeSearch functor (negamax / alphaBeta / pvs / idab)
  sources.mlb / gametree.mlb
examples/
  demo.sml        coin game + fixed tree: all four algorithms compared
test/
  harness.sml     shared assertion harness
  test.sml        45 deterministic checks
  entry.sml / main.sml
tools/polybuild   Poly/ML build wrapper
```

## Tests

**45 deterministic checks** covering:

- Negamax leaf eval (depth 0 calls `eval` directly)
- 2-ply minimax with hand-computed reference value (leaves: 3 5 2 9 → root = 3)
- 3-ply minimax with reference value (leaves: 3 5 2 9 1 7 4 2 → root = −2)
- **Pruning oracle**: alpha-beta returns identical score and move as negamax
- **PVS oracle**: pvs returns identical result as alpha-beta
- **IDAB oracle**: iterative-deepening agrees with direct alpha-beta
- `bestMove` wrapper: correct move selection and `NONE` at terminal
- Forced-move game: single legal move throughout; depth-1 and depth-3 scores
- Terminal-only game: eval called directly at depth 0
- States without moves, negative depths, scores outside `±INF`
- `mateSearch` and `bestMove`: fastest win, slowest loss, distance in plies
- Pseudo-random trees: every search agrees with negamax, and narrow windows
  return correct bounds
- `INF` sanity (> 0 and > 100000)

Run `make all-tests` to verify byte-identical output under both compilers.

## License

MIT. See [LICENSE](LICENSE).
