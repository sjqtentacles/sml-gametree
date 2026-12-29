(* gametree.sml

   Pure Standard ML adversarial game-tree search.
   Functor GameTreeSearch (G : GAME) : GAME_SEARCH

   Algorithms
   ----------
   negamax    — plain minimax (no pruning); correctness oracle
   alphaBeta  — negamax + alpha-beta pruning
   pvs        — principal-variation search (NegaScout)
   idab       — iterative-deepening alpha-beta (uses alphaBeta)

   All depth-bounded, deterministic, no FFI/clock/randomness.
   Safe with MLton 32-bit int: INF = 10^6.

   Mate scores
   -----------
   A score beyond +-mateBound is a forced win or loss. Its magnitude shrinks
   by 1 for each ply it is backed up, so a win n plies away scores INF - n and
   the search prefers the fastest win and the slowest loss. Other scores are
   backed up unchanged.
*)

functor GameTreeSearch (G : GAME) : GAME_SEARCH =
struct
  type state = G.state
  type move  = G.move

  val INF = 1000000
  val mateBound = INF - 1000

  (* The score of a node, from the score its child reports. *)
  fun backUp c =
    if c > mateBound then ~ (c - 1)
    else if c < ~mateBound then ~ (c + 1)
    else ~ c

  (* A bound of the search window as the child sees it, so that comparing the
     child's score with `childBound w` is comparing `backUp` of it with w: the
     magnitude of a mate bound grows by 1 on the way down. It saturates at the
     largest int. `~mateBound` and `mateBound` themselves are reached both from
     an unchanged score and from a shrunk one, so which side they fall on
     depends on whether the bound is the child's alpha or its beta. *)
  fun grow n =
    case Int.maxInt of
      SOME m => if n >= m then m else n + 1
    | NONE => n + 1
  fun childAlpha beta =
    if beta <= ~mateBound then grow (~ beta)
    else if beta > mateBound then ~ (grow beta)
    else ~ beta
  fun childBeta alpha =
    if alpha >= mateBound then ~ (grow alpha)
    else if alpha < ~mateBound then grow (~ alpha)
    else ~ alpha

  (* ------------------------------------------------------------------ *)
  (* Plain negamax — the reference oracle.                               *)
  fun negamax depth state =
    if depth <= 0 orelse G.terminal state
    then (G.eval state, NONE)
    else
      let
        fun score m = backUp (#1 (negamax (depth - 1) (G.apply state m)))
        fun loop [] best bm = (best, bm)
          | loop (m :: ms) best bm =
              let val s = score m
              in  if s > best
                  then loop ms s (SOME m)
                  else loop ms best bm
              end
      in
        (* seed with first move so best move is always SOME when there is one *)
        case G.moves state of
          [] => (G.eval state, NONE)
        | (first :: rest) => loop rest (score first) (SOME first)
      end

  (* ------------------------------------------------------------------ *)
  (* Alpha-beta negamax.                                                  *)
  fun alphaBeta depth alpha beta state =
    if depth <= 0 orelse G.terminal state
    then (G.eval state, NONE)
    else
      let
        fun score a m =
          backUp (#1 (alphaBeta (depth - 1) (childAlpha beta) (childBeta a)
                                (G.apply state m)))
        fun loop [] a best bm = (best, bm)
          | loop (m :: ms) a best bm =
              let val s = score a m
              in  if s >= beta
                  then (s, SOME m)       (* beta cutoff *)
                  else
                    let val a' = if s > a then s else a
                        val (best', bm') = if s > best
                                           then (s, SOME m)
                                           else (best, bm)
                    in  loop ms a' best' bm' end
              end
      in
        case G.moves state of
          [] => (G.eval state, NONE)
        | (first :: rest) =>
            let
              val s1 = score alpha first
              val a1 = if s1 > alpha then s1 else alpha
            in
              if s1 >= beta then (s1, SOME first)
              else loop rest a1 s1 (SOME first)
            end
      end

  (* ------------------------------------------------------------------ *)
  (* Principal-variation search (NegaScout).                             *)
  fun pvs depth alpha beta state =
    if depth <= 0 orelse G.terminal state
    then (G.eval state, NONE)
    else
      let
        val ms = G.moves state
        (* score of move m searched with window (lo, hi) *)
        fun score lo hi m =
          backUp (#1 (pvs (depth - 1) (childAlpha hi) (childBeta lo)
                          (G.apply state m)))
        fun loop [] a best bm = (best, bm)
          | loop (m :: ms2) a best bm =
              let
                (* zero-window search *)
                val s0 = score a (a + 1) m
                val s =
                  if s0 > a andalso s0 < beta
                  then score s0 beta m   (* re-search with full window *)
                  else s0
                val a' = if s > a then s else a
                val (best', bm') = if s > best
                                   then (s, SOME m)
                                   else (best, bm)
              in
                if s >= beta then (s, SOME m)
                else loop ms2 a' best' bm'
              end
      in
        case ms of
          [] => (G.eval state, NONE)
        | (first :: rest) =>
            let
              val s1 = score alpha beta first
              val a1 = if s1 > alpha then s1 else alpha
              val (best, bm) =
                if s1 >= beta then (s1, SOME first)
                else loop rest a1 s1 (SOME first)
            in
              (best, bm)
            end
      end

  (* ------------------------------------------------------------------ *)
  (* Iterative-deepening alpha-beta.  The window is every int, so no score
     can cut off at the root, whatever the range of G.eval.              *)
  val top = getOpt (Int.maxInt, INF)

  fun idab maxDepth state =
    let
      fun iter d =
        let val result = alphaBeta d (~top) top state
        in if d >= maxDepth then result else iter (d + 1) end
    in
      iter 1
    end

  fun bestMove depth state =
    if G.terminal state then NONE
    else #2 (idab depth state)

end
