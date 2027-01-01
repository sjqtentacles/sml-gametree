# sml-gametree

[![CI](https://github.com/sjqtentacles/sml-gametree/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-gametree/actions/workflows/ci.yml)

A pure Standard ML adversarial game-tree search library: **negamax**, **alpha-beta pruning**, **principal-variation search (NegaScout)**, and **iterative-deepening alpha-beta**, exposed as a functor over a user-supplied `GAME` signature. Further functors add a **transposition table**, **killer/history move ordering**, **extra turns** and **quiescence search**, and every search can report its principal variation and node counts.

No dependencies, no FFI, no threads, no clock, no randomness. All searches are depth-bounded and deterministic — identical results under **MLton** and **Poly/ML**. This is the missing generic search engine for the sjqtentacles SML game ecosystem; `sml-tictactoe`, `sml-connect4`, `sml-checkers`, `sml-othello`, and `sml-mancala` all vendor it.

## Algorithm overview

| Function | Description |
|---|---|
| `negamax` | Plain minimax; exact result; use as a correctness oracle |
| `alphaBeta` | Negamax + alpha-beta pruning; same result, faster |
| `pvs` | Principal-variation search (NegaScout); searches every move after the first with a zero window and again with `(score, beta)` when that lands inside the window |
| `idab` | Iterative-deepening alpha-beta; runs depth 1..N (at least depth 1), returns the deepest result |
| `mateSearch` | Deepening alpha-beta that prefers the fastest win and the slowest loss, and reports the distance |
| `bestMove` | The move of `mateSearch`; returns `NONE` if terminal |
| `search`, `searchFull` | `alphaBeta` and `negamax` returning the principal variation, nodes visited and cutoffs |
| `deepen`, `idabBudget` | Iterative deepening with the previous best move first, an optional node budget and optional aspiration windows |

| Functor | Needs, on top of `GAME` | Adds |
|---|---|---|
| `GameTreeSearch` | nothing | everything in the table above |
| `GameTreeSearchTT` | `same` | a transposition table for `alphaBeta`, `pvs`, `idab`, `search`, `deepen` |
| `GameTreeSearchOrdered` | `sameMove`, `order`, `moveIndex` | PV move, killer moves and history ordering |
| `GameTreeSearchTurns` | `sameMover` | games where a player may move twice in a row |
| `GameTreeSearchQuiet` | `noisy` | quiescence search at the depth cut |

## Usage

Implement the `GAME` signature for your game:

```sml
structure MyGame : GAME =
struct
  type state = ...
  type move  = ...
  fun hash     s   = ...   (* int hash; equal states -> same hash *)
  fun moves    s   = ...   (* legal moves; a state with none is evaluated *)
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

  type result = {score : int, best : move option, pv : move list,
                 depth : int, nodes : int, cutoffs : int}
  val search     : {depth : int, alpha : int, beta : int} -> state -> result
  val searchFull : int -> state -> result
  val deepen     : {maxDepth : int, maxNodes : int option, window : int option}
                   -> state -> result
  val idabBudget : {maxDepth : int, maxNodes : int} -> state -> result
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

### Principal variation, node counts, budgets

`search {depth, alpha, beta}` is `alphaBeta` and `searchFull depth` is
`negamax`, both returning a `result`: the score, the line of play it was backed
up along (`pv`, with `best` its first move), the number of states visited and
the number of beta cutoffs. When the score is exact the line ends in the state
whose `eval` is the score.

```sml
val r = MySearch.search {depth = 6, alpha = ~MySearch.INF, beta = MySearch.INF} pos
(* #score r, #pv r, #nodes r, #cutoffs r *)
```

`deepen {maxDepth, maxNodes, window}` deepens one ply at a time and tries the
best root move of the previous depth first. With `maxNodes = SOME n` it stops
before visiting more than `n` states and returns the last depth it completed
(`depth = 0` with the static value and the first move if there was none). With
`window = SOME w` each depth is searched in the aspiration window
`(previous score - w, previous score + w)` and again with the failed side
opened when the score falls outside. A completed depth `d` gives the score
and the move of `idab d`. (Only if some state scores `Int.maxInt` or
`~Int.maxInt` can the move be another one of the same score; that cannot
happen while `eval` stays within `±INF`.) `idabBudget {maxDepth, maxNodes}` is
`deepen` with a budget and no window.

```sml
val r = MySearch.idabBudget {maxDepth = 12, maxNodes = 200000} pos
(* #depth r is the depth reached, #best r the move to play *)
```

### Transposition table

```sml
signature HASHED_GAME = sig include GAME val same : state * state -> bool end

functor GameTreeSearchTT (G : HASHED_GAME) : GAME_SEARCH_TT

  type table
  val newTable  : int -> table        (* number of slots, two entries each *)
  val maxSlots  : int                 (* 16777216; newTable raises Size above it *)
  val clear     : table -> unit
  val slots     : table -> int
  val entries   : table -> int
  val alphaBeta : table -> int -> int -> int -> state -> int * move option
  val pvs       : table -> int -> int -> int -> state -> int * move option
  val idab      : table -> int -> state -> int * move option
  val search    : table -> {depth : int, alpha : int, beta : int} -> state -> result
  val deepen    : table -> int -> state -> result
```

This is where `GAME.hash` is used: `hash s mod slots` picks the slot and `same`
confirms the state, so collisions cost speed, never correctness. Any `int` is a
usable hash value, negative ones and `Int.minInt` included. Each slot keeps the deepest entry and the most recent other one.
An entry is only used for a search of exactly its own depth, so the score
still agrees with `negamax` at that depth whenever it lies inside the window,
whatever the table holds; entries of other depths supply the move to try
first. The move returned is a best move, though not necessarily the first of
several equal ones. A table can be kept across calls, depths and positions of
one game.

```sml
structure TT = GameTreeSearchTT(MyGame)
val table = TT.newTable 65536
val (score, move) = TT.idab table 8 pos
```

`newTable n` gives one slot for `n < 1` and raises `Size` for `n > maxSlots`
(2^24), under both compilers and before allocating anything.

**`hash` must not raise.** The functor does not handle an exception from `hash`;
it comes out of the search that was running. The usual case is `Overflow`: a
hash like `h * 31 + v` over the cells of a board leaves a 32-bit `int` (MLton's
default) after a few cells and raises there, while the same code runs under
Poly/ML, whose `int` is wider. Nothing inside the functor can repair that, so
write the hash with `GameHash`, which cannot overflow:

```sml
structure GameHash : GAME_HASH

  val bits    : int                 (* 30 *)
  val empty   : int
  val combine : int * int -> int    (* combine (hash so far, next int) *)
  val ints    : int list -> int     (* combine over a list, from empty *)

fun hash (board, side) = GameHash.combine (GameHash.ints board, side)
```

`combine` and `ints` accept any ints, never raise, and return a value from 0
to 2^30 - 1 that depends only on the integers given, not on the compiler or the
width of `int`. It is a table hash, not a cryptographic one.

### Move ordering

```sml
signature ORDERED_GAME =
sig
  include GAME
  val sameMove  : move * move -> bool
  val order     : state -> move list -> move list   (* static order; may be the identity *)
  val moveIndex : move -> int                       (* key for the history table *)
end

functor GameTreeSearchOrdered (G : ORDERED_GAME) : GAME_SEARCH_ORDERED

  val search : {depth : int, alpha : int, beta : int} -> state -> result
  val deepen : int -> state -> result
```

At each node the moves are tried in this order: the move of the previous
iteration's principal variation (`deepen`), the two killer moves of the ply,
then the rest in `order`, stably sorted by history count (a merge sort:
O(n log n) for the n moves of a node). The score agrees with `negamax`, and so
with `alphaBeta`, whenever it lies strictly inside the window. When it falls
outside, it is a bound on the same side as `alphaBeta`'s but not necessarily
the same number, because a fail-soft bound is the score of whichever move cut
off first and the moves are tried in another order. For example, with moves
scoring 5 and 7 and the window (0, 4), `alphaBeta` returns 5 and a search that
tries the second move first returns 7; both say "at least 4".

### Extra turns

```sml
signature TURN_GAME = sig include GAME val sameMover : state * state -> bool end

functor GameTreeSearchTurns (G : TURN_GAME) : GAME_SEARCH_TURNS

  val negamax    : int -> state -> int * move option
  val alphaBeta  : int -> int -> int -> state -> int * move option
  val idab       : int -> state -> int * move option
  val search     : {depth : int, alpha : int, beta : int} -> state -> result
  val searchFull : int -> state -> result
```

`GameTreeSearch` negates the score on every ply, which is only right when the
players alternate strictly. Here `sameMover (s, apply s m)` says whether the
player who made `m` moves again, and the score is negated (and the window
swapped) only when the mover changed. `eval` stays relative to the side to
move.

### Quiescence

```sml
signature NOISY_GAME = sig include GAME val noisy : state -> move list end

functor GameTreeSearchQuiet (G : NOISY_GAME) : GAME_SEARCH_QUIET

  val quiesce    : {maxPly : int, alpha : int, beta : int} -> state -> result
  val search     : {depth : int, maxPly : int, alpha : int, beta : int} -> state -> result
  val searchFull : {depth : int, maxPly : int} -> state -> result
```

Where the depth runs out, `search` does not trust `eval` at once: the side to
move may stand pat on it or play any `noisy` move (captures, say), and so on
for at most `maxPly` plies. `searchFull` is the same value without pruning.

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

=== Tic-tac-toe from the empty board (depth 9) ===
  negamax (searchFull)   score=0 nodes=549946 cutoffs=0
  alpha-beta (search)    score=0 nodes=16811 cutoffs=7795
  ordered alpha-beta     score=0 nodes=5009 cutoffs=2281
  transposition table    score=0 nodes=4402 cutoffs=1560
  same table, again      score=0 nodes=1 cutoffs=0
  principal variation: 0 4 1 2 6 3 5 7 8
  table: 1836 entries in 8191 slots

=== Iterative deepening under a node budget ===
  maxNodes=5  completed depth=0 nodes=5 best=0
  maxNodes=100  completed depth=2 nodes=100 best=0
  maxNodes=1000  completed depth=4 nodes=1000 best=0
  maxNodes=10000  completed depth=6 nodes=10000 best=0
  maxNodes=100000  completed depth=9 nodes=43356 best=0
  no budget, aspiration window 1: depth=9 score=0 nodes=39562

=== Quiescence: take 1, lose 9 to the recapture ===
  plain depth 1      score=1 move=capture
  quiescent depth 1  score=0 move=wait

=== Extra turn: move 0 lets player 0 move again ===
  GameTreeSearch       score=2 move=1   (negates every ply: wrong here)
  GameTreeSearchTurns  score=3 move=0

=== A hash for a table: 64 cells, no overflow ===
  GameHash.ints board = 29125974  (slot 6969 of 8191)
  with the side to move: 630523098
  newTable (maxSlots + 1): Size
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
  gametree.sig    GAME, GAME_SEARCH and the signatures of the other functors
  gametree.sml    GameTreeSearch, GameTreeSearchTT, GameTreeSearchOrdered,
                  GameTreeSearchTurns, GameTreeSearchQuiet, GameHash
  sources.mlb / gametree.mlb
examples/
  demo.sml        coin game + fixed tree: all four algorithms compared;
                  tic-tac-toe node counts, node budget, quiescence, extra turns,
                  GameHash
test/
  harness.sml     shared assertion harness
  test.sml        226 deterministic checks
  entry.sml / main.sml
tools/polybuild   Poly/ML build wrapper
```

## Tests

**226 deterministic checks** covering:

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
- `INF` sanity (> 0 and > 100000), and `INF = 1000000`
- `search`, `searchFull`: principal variation, node counts against
  `(b^(d+1) - 1) / (b - 1)` on uniform trees, cutoffs
- `deepen`, `idabBudget`: score and move of `idab` for every aspiration
  window; every node budget returns the result of the depth it reports
- One functor runs every search of every functor against `negamax` (score,
  best move, principal variation) on pseudo-random trees, a game with a cycle,
  tic-tac-toe, Nim and connect-3
- Transposition table: bounds for narrow windows with one table shared by all
  searches, tables of 1 slot, all states in one slot, negative hashes, best
  move after earlier searches left bounds behind, fewer nodes on Nim
- Move ordering: same score, fewer nodes on a worst-first tree
- Move ordering in narrow windows: 11 250 window and root pairs for each of
  three static orders, exact inside the window and a bound on the right side
  outside it; node counts with 200 moves a node fixed against the earlier
  insertion sort; a cutoff 60 000 plies deep
- `deepen` with leaves at `Int.maxInt`: score of `idab`, a best move
- Table sizes: `Size` above `maxSlots`; hashes of `Int.minInt` and
  `Int.maxInt`; a hash that raises `Overflow` is passed on
- `GameHash`: fixed values (so both compilers must agree), range at the ends
  of `int`, spread over a table, tic-tac-toe through a 64-cell hash
- Extra turns: hand-computed trees and an explicit two-player minimax oracle
- Quiescence: a capture chain with the horizon effect, ply caps, pruned
  against unpruned search
- Known values: tic-tac-toe is a draw with 549 946 nodes in its full tree;
  Nim is won exactly when the nim-sum is not 0; 4x4 connect-3 is a first-player
  win in 9 plies (computed here, all searches agreeing)

Run `make all-tests` to verify byte-identical output under both compilers.

## License

MIT. See [LICENSE](LICENSE).
