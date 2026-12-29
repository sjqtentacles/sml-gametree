(* gametree.sig

   Signatures for the sml-gametree adversarial game-tree search library.
   The implementation (gametree.sml) provides functor GameTreeSearch.

   Usage:
     structure MySearch = GameTreeSearch(MyGame)
     val (score, mv) = MySearch.bestMove 6 initialState

   Algorithms (all depth-bounded, deterministic, no FFI/clock):
     negamax    — plain minimax; the correctness oracle
     alphaBeta  — negamax + alpha-beta pruning (same result, faster)
     pvs        — principal-variation search / NegaScout
     idab       — iterative-deepening alpha-beta
     bestMove   — IDAB convenience wrapper
*)

signature GAME =
sig
  type state
  type move

  val hash     : state -> int
  val moves    : state -> move list
  val apply    : state -> move -> state
  val terminal : state -> bool
  val eval     : state -> int
end

signature GAME_SEARCH =
sig
  type state
  type move

  (* The score to return from `eval` for a decided game: INF for a win of the
     side to move, ~INF for a loss. A score beyond +-(INF - 1000) counts as such
     a mate score, and its magnitude shrinks by 1 for each ply it is backed up:
     a win n plies away scores INF - n. Heuristic values should therefore stay
     within +-(INF - 1000). *)
  val INF       : int

  (* The first argument is the depth in plies; 0 or less just evaluates the
     state. A state without moves is evaluated even if it is not `terminal`,
     and has no best move.

     `alphaBeta depth alpha beta` and `pvs depth alpha beta` agree with
     `negamax` when the result lies strictly between alpha and beta; otherwise
     the score is only a bound and the move may differ. (~INF, INF) covers every
     result as long as `eval` stays within +-INF. Bounds must be negatable
     (not Int.minInt). `idab` and `bestMove` always agree with `negamax`, and
     search at least one ply. *)
  val negamax   : int -> state -> int * move option
  val alphaBeta : int -> int -> int -> state -> int * move option
  val pvs       : int -> int -> int -> state -> int * move option
  val idab      : int -> state -> int * move option
  val bestMove  : int -> state -> move option
end
