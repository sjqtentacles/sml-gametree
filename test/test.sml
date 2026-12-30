(* test.sml — tests for sml-gametree.
   Written BEFORE the implementation; compile must fail or tests must fail
   until the implementation is provided (TDD red phase).

   Reference-vector strategy:
   1. A tiny hand-coded game tree where the minimax value is known exactly.
   2. Alpha-beta must agree with plain negamax on every node (pruning oracle).
   3. Iterative-deepening must agree with a single deep search.
   4. A forced-move game (one legal move throughout) — best move = that move.
   5. A "coin-flip" terminal game: zero-depth search just calls eval.
   6. PVS must agree with alpha-beta.
*)

(* ------------------------------------------------------------------ *)
(* A deterministic micro-game tree for testing.
   The game is a binary tree of depth D.  At each non-terminal node the
   side to move has exactly 2 moves.  At leaf nodes the value is given
   by a predefined table keyed on (depth, index) where index counts left
   to right.  All values are within ±100.

   Tree layout at depth 2 (4 leaves):
        root                max-player
        / \
       A   B                min-player
      / \ / \
     L0 L1 L2 L3            leaf values: 3  5  2  9

   Minimax:
     A = min(3,5) = 3    [from max-player POV: negamax sees +3 at A]
     B = min(2,9) = 2    [negamax sees +2 at B]
     root = max(3,2) = 3 [root score = 3, best move = A]
*)

(* ---- minimal game implementation for the test tree ---- *)
structure TestGame : GAME =
struct
  (* state = (depth_remaining, node_index)
     depth 0 => terminal leaf
     node_index counts nodes left-to-right at the current depth *)
  type state = int * int
  type move  = int   (* 0 = left child, 1 = right child *)

  (* leaf values for depth_remaining=0 at node indices *)
  val leafValues = Array.fromList
    [3, 5, 2, 9,   (* depth 2 nodes 0..3 *)
     1, 7, 4, 2, 8, 3, 6, 1, 5, 9, 2, 4]  (* depth 3..4 extras *)

  fun leafVal idx =
    if idx < Array.length leafValues then Array.sub (leafValues, idx)
    else (idx mod 7) - 3   (* fallback for deeper tests *)

  fun hash (d, i) = d * 1000 + i

  fun moves (0, _) = []
    | moves _      = [0, 1]

  fun apply (d, i) m = (d - 1, i * 2 + m)

  fun terminal (d, _) = (d = 0)

  (* At leaves, return the raw value.  The negamax convention requires that
     eval is from the perspective of the side TO MOVE.  In this test game
     the side to move alternates between "maximiser" and "minimiser" per
     depth level.  We encode the perspective flip in the value itself:
     at even depths (maximiser to move) values are +; at odd (minimiser) they
     are negated so negamax can add them uniformly. *)
  fun eval (0, i) =
        (* The node at depth 0 has index i; the depth of the LEAF in the
           original 2-ply tree is 0. The maximiser is at the root (depth 2)
           and the minimiser is at depth 1 (depth_remaining 1 from root).
           Perspective: the side to move at depth 0 is the minimiser's child,
           i.e. maximiser again.  We just return the table value directly. *)
        leafVal i
    | eval _ = 0   (* non-terminal: never called by the search *)
end

(* ---- a "one move" game: only one legal move at every state ---- *)
structure ForceGame : GAME =
struct
  type state = int   (* 0..N = depths remaining *)
  type move  = unit
  fun hash d = d
  fun moves 0 = []
    | moves _ = [()]
  fun apply d () = d - 1
  fun terminal d = (d = 0)
  fun eval 0 = 42   (* leaf value *)
    | eval _ = 0
end

(* ---- coin-flip game: terminal immediately ---- *)
structure CoinGame : GAME =
struct
  type state = int   (* always terminal *)
  type move  = unit
  fun hash s = s
  fun moves _ = []
  fun apply s _ = s
  fun terminal _ = true
  fun eval 5 = 17
    | eval _ = 0
end

(* ---- never terminal, but no moves either; eval = the state ---- *)
structure StuckGame : GAME =
struct
  type state = int
  type move  = int
  fun hash s = s
  fun moves _ = []
  fun apply s _ = s
  fun terminal _ = false
  fun eval s = s
end

(* ---- one ply to leaves scored outside +-INF ---- *)
structure WideGame : GAME =
struct
  type state = int   (* 0 = root; 1, 2 = leaves *)
  type move  = int
  fun hash s = s
  fun moves 0 = [1, 2]
    | moves _ = []
  fun apply _ m = m
  fun terminal s = s > 0
  fun eval 1 = ~2000000
    | eval 2 = ~3000000
    | eval _ = 0
end

(* ---- the side to move at 0 can win at once (Take) or stall for ever ---- *)
datatype stallMove = Stall | Take | Back
structure StallGame : GAME =
struct
  type state = int   (* 0 = me to move, 1 = opponent to move, 2 = I won *)
  type move  = stallMove
  fun hash s = s
  fun moves 0 = [Stall, Take]
    | moves 1 = [Back]
    | moves _ = []
  fun apply 0 Take = 2
    | apply 0 _    = 1
    | apply _ _    = 0
  fun terminal s = s = 2
  fun eval 2 = ~1000000
    | eval _ = 0
end

(* ---- take 1 or 2 coins, taking the last one wins ---- *)
structure PileGame : GAME =
struct
  type state = int
  type move  = int
  fun hash n = n
  fun moves 0 = []
    | moves 1 = [1]
    | moves _ = [1, 2]
  fun apply n m = n - m
  fun terminal n = n = 0
  fun eval 0 = ~1000000
    | eval _ = 0
end

(* ---- an explicit tree; a move is the index of a child ---- *)
datatype tree = Leaf of int | Node of tree list
structure ExplicitGame : GAME =
struct
  type state = tree
  type move  = int
  fun hash _ = 0
  fun moves (Leaf _)  = []
    | moves (Node ts) = List.tabulate (length ts, fn i => i)
  fun apply (Node ts) m = List.nth (ts, m)
    | apply t _ = t
  fun terminal (Leaf _) = true
    | terminal _ = false
  fun eval (Leaf v) = v
    | eval _ = 0
end

(* ---- pseudo-random trees with few distinct scores, many of them wins and
   losses ---- *)
structure RandomGame : GAME =
struct
  type state = int * int   (* plies left, seed below 10007 *)
  type move  = int
  fun hash (_, s) = s
  fun moves (_, s) = List.tabulate (s mod 4, fn i => i)
  fun apply (d, s) m = (d - 1, (s * 131 + m * 4001 + 17) mod 10007)
  fun terminal (d, s) = d = 0 orelse s mod 11 = 0
  val scores = Vector.fromList
    [~1000000, 1000000, ~1000000, 1000000, 0, 1, ~1, 50, ~50,
     999999, ~999999, 999000, ~999000, 2, ~2, 3, ~3]
  fun eval (_, s) = Vector.sub (scores, s div 11 mod 17)
end

(* ---- the same trees, but a state still in play never looks decided, and no
   score is so close to INF that the oracle below takes it for a win ---- *)
structure MateGame : GAME =
struct
  open RandomGame
  fun eval s =
    let val v = RandomGame.eval s
        val over = terminal s orelse null (moves s)
    in
      if Int.abs v < 999999 orelse (over andalso Int.abs v = 1000000) then v
      else 7
    end
end

(* ---- instantiate search modules ---- *)
structure TS = GameTreeSearch(TestGame)
structure FS = GameTreeSearch(ForceGame)
structure CS = GameTreeSearch(CoinGame)
structure StuckS = GameTreeSearch(StuckGame)
structure WideS = GameTreeSearch(WideGame)
structure StallS = GameTreeSearch(StallGame)
structure PileS = GameTreeSearch(PileGame)
structure ES = GameTreeSearch(ExplicitGame)
structure RS = GameTreeSearch(RandomGame)
structure MS = GameTreeSearch(MateGame)

(* ------------------------------------------------------------------ *)
structure Tests =
struct
  open Harness

  (* Hand-computed minimax for the 2-ply tree:
       leaves: 3 5 2 9
       depth-1 nodes (minimiser): min(3,5)=3  min(2,9)=2
       root (maximiser): max(3,2)=3  best move=left(0) *)
  val twoPlies = (2, 0)   (* root state: depth_remaining=2, index=0 *)

  fun runAll () =
    let
      (* ---- negamax ---- *)
      val () = section "negamax: 0-depth is just eval"
      val (s0, m0) = TS.negamax 0 (0, 0)   (* leaf 0 => value 3 *)
      val () = checkInt "leaf 0 score=3" (3, s0)
      val () = check "leaf 0 move=NONE" (m0 = NONE)

      val () = section "negamax: 2-ply tree"
      val (s2, m2) = TS.negamax 2 twoPlies
      val () = checkInt "2-ply root score=3" (3, s2)
      val () = check "2-ply best move=0 (left)" (m2 = SOME 0)

      (* verify the right subtree score: (2,0) right child is (1,1)
         its leaves are (0,2)=2 and (0,3)=9  min(2,9)=2 *)
      val (sR, _) = TS.negamax 2 (2, 1)
      val () = checkInt "right subtree score=min(2,9)=2" (2, sR)

      (* ---- alpha-beta agrees with negamax ---- *)
      val () = section "alpha-beta: agrees with negamax (pruning oracle)"
      val (sa2, ma2) = TS.alphaBeta 2 (~TS.INF) TS.INF twoPlies
      val () = checkInt "ab score = negamax score" (s2, sa2)
      val () = check "ab move = negamax move" (m2 = ma2)

      (* single-leaf test *)
      val (sa0, _) = TS.alphaBeta 0 (~TS.INF) TS.INF (0, 0)
      val () = checkInt "ab leaf score=3" (3, sa0)

      (* ---- PVS agrees with alpha-beta ---- *)
      val () = section "pvs: agrees with alpha-beta"
      val (sp2, mp2) = TS.pvs 2 (~TS.INF) TS.INF twoPlies
      val () = checkInt "pvs score = ab score" (sa2, sp2)
      val () = check "pvs move = ab move" (ma2 = mp2)

      (* ---- iterative-deepening agrees ---- *)
      val () = section "idab: agrees with alpha-beta"
      val (sid, mid) = TS.idab 2 twoPlies
      val () = checkInt "idab score = ab score" (sa2, sid)
      val () = check "idab move = ab move" (ma2 = mid)

      (* ---- bestMove ---- *)
      val () = section "bestMove"
      val bm = TS.bestMove 2 twoPlies
      val () = check "bestMove=SOME 0" (bm = SOME 0)
      val bm0 = TS.bestMove 0 (0, 0)
      val () = check "bestMove at terminal=NONE" (bm0 = NONE)

      (* ---- forced-move game ---- *)
      val () = section "forced-move game"
      val (sf, mf) = FS.negamax 3 3   (* depth 3 from state 3 *)
      (* At each level there's only one move; leaves evaluate to 42.
         Negamax propagates 42 back (negated each ply):
           depth 0 -> +42
           depth 1 -> -(+42) = -42  (side to move prefers the child's -42 negated)
         Wait: negamax returns the value from the side-to-move's perspective.
         With depth 3 and leaf eval=42:
           At depth 0 (leaf): score = 42
           At depth 1: only child score = 42 (from child's perspective).
                       Parent takes -child = -42; best score from parent's view = -42.
           At depth 2: -(-42) = 42
           At depth 3: -(42) = -42
         So the root score is -42 (the side to move at depth 3 is about to
         lose 3 moves away). *)
      val () = checkInt "forced game depth-3 score=-42" (~42, sf)
      val () = check "forced game move=SOME()" (mf = SOME ())

      val (sf1, mf1) = FS.negamax 1 1
      val () = checkInt "forced game depth-1 score=-42" (~42, sf1)
      val () = check "forced game depth-1 move=SOME()" (mf1 = SOME ())

      (* ---- coin-flip terminal game ---- *)
      val () = section "terminal game: eval called directly"
      val (sc, mc) = CS.negamax 5 5
      val () = checkInt "terminal score=17" (17, sc)
      val () = check "terminal move=NONE" (mc = NONE)

      (* ---- INF value sanity ---- *)
      val () = section "INF"
      val () = check "INF > 0" (TS.INF > 0)
      val () = check "INF is large" (TS.INF > 100000)

      (* ---- deeper 3-ply tree ---- *)
      (* leaf values 0..7: 3 5 2 9  1 7 4 2
         depth-1 min:    min(3,5)=3  min(2,9)=2  min(1,7)=1  min(4,2)=2
         depth-2 max:    max(3,2)=3               max(1,2)=2
         depth-3 min (root): min(3,2)=2   best move=right(1)  *)
      val () = section "negamax: 3-ply"
      val (s3, m3) = TS.negamax 3 (3, 0)
      (* The 3-ply root is a minimiser-to-move (from root at depth 3,
         depth_remaining 3 means 3 plies left, which is the maximiser at root
         in a standard game.  Our TestGame always makes the root the maximiser.)
         Re-check by hand with negamax (all from maximiser perspective via ±):
           8 leaves: 3 5 2 9 1 7 4 2
           negamax at depth 0 returns leaf value as-is.
           negamax at depth 1 (minimiser) returns max(-child) = best of negated children.
             node(1,0): children (0,0)=3,(0,1)=5 -> max(-3,-5)=-3
             node(1,1): children (0,2)=2,(0,3)=9 -> max(-2,-9)=-2
             node(1,2): children (0,4)=1,(0,5)=7 -> max(-1,-7)=-1
             node(1,3): children (0,6)=4,(0,7)=2 -> max(-4,-2)=-2
           negamax at depth 2 (maximiser):
             node(2,0): children -(-3)=3, -(-2)=2 -> max(3,2)=3
             node(2,1): children -(-1)=1, -(-2)=2 -> max(1,2)=2
           negamax at depth 3 (minimiser):
             node(3,0): children -(3)=-3, -(2)=-2 -> max(-3,-2)=-2
             score = -2, best move = right(1)
      *)
      val () = checkInt "3-ply root score=-2" (~2, s3)
      val () = check "3-ply best move=1 (right)" (m3 = SOME 1)

      (* alpha-beta agrees on 3-ply *)
      val (sab3, mab3) = TS.alphaBeta 3 (~TS.INF) TS.INF (3, 0)
      val () = checkInt "ab 3-ply agrees" (~2, sab3)
      val () = check "ab 3-ply move agrees" (m3 = mab3)

      val inf = TS.INF

      (* ---- no moves, although not terminal ---- *)
      val () = section "state without moves: evaluated"
      val () = check "negamax" (StuckS.negamax 1 7 = (7, NONE))
      val () = check "alphaBeta" (StuckS.alphaBeta 1 (~inf) inf 7 = (7, NONE))
      val () = check "pvs" (StuckS.pvs 1 (~inf) inf 7 = (7, NONE))
      val () = check "bestMove" (StuckS.bestMove 3 7 = NONE)

      (* ---- negative depth ---- *)
      val () = section "negative depth: same as depth 0"
      val () = check "negamax" (TS.negamax ~1 twoPlies = (0, NONE))
      val () = check "alphaBeta" (TS.alphaBeta ~1 (~inf) inf twoPlies = (0, NONE))
      val () = check "pvs" (TS.pvs ~1 (~inf) inf twoPlies = (0, NONE))

      (* ---- scores outside +-INF ---- *)
      val () = section "idab, bestMove: scores outside +-INF"
      val () = check "idab agrees with negamax"
                 (WideS.idab 1 0 = WideS.negamax 1 0)
      val () = check "bestMove" (WideS.bestMove 1 0 = SOME 2)

      (* ---- distance of wins and losses ---- *)
      val () = section "mateSearch, bestMove: distance of a win"
      val () = check "bestMove takes the immediate win instead of stalling"
                 (StallS.bestMove 3 0 = SOME Take)
      val () = check "mateSearch"
                 (StallS.mateSearch 3 0
                  = {score = inf, plies = SOME 1, move = SOME Take})
      val () = check "other searches still score INF exactly, first move first"
                 (List.all (fn r => r = (inf, SOME Stall))
                    [StallS.negamax 3 0, StallS.idab 3 0,
                     StallS.pvs 3 (~inf) inf 0, StallS.alphaBeta 3 (~inf) inf 0])
      (* From n coins: 4 is won in 3 plies, 6 is lost in 4 and 5 is won in 3. *)
      val () = check "pile: score and plies"
                 (List.map (fn n => let val r = PileS.mateSearch 10 n
                                    in (#score r, #plies r) end)
                    [0, 1, 2, 3, 4, 5, 6]
                  = [(~inf, SOME 0), (inf, SOME 1), (inf, SOME 1),
                     (~inf, SOME 2), (inf, SOME 3), (inf, SOME 3),
                     (~inf, SOME 4)])
      (* Move 0 loses in 2 plies when the reply is the faster of its two wins;
         move 1 holds out for 4 plies. *)
      val lost0 = Leaf (~inf)
      val lost2 = Node [Node [lost0]]
      val slow = Node [Node [lost2, lost0], Node [lost2]]
      val () = check "slowest loss against the fastest win"
                 (ES.mateSearch 6 slow
                  = {score = ~inf, plies = SOME 4, move = SOME 1})
      val () = check "nothing decided within the depth"
                 (PileS.mateSearch 3 6
                  = {score = 0, plies = NONE, move = SOME 1})

      (* ---- pseudo-random trees ---- *)
      val () = section "pseudo-random trees"
      val roots = List.tabulate (400, fn i => (1 + i mod 6, i * 25 + 3))
      val () = check "alphaBeta, pvs and idab agree with negamax"
        (List.all
           (fn s as (d, _) =>
              let val r = RS.negamax d s
              in
                RS.alphaBeta d (~inf - 1) (inf + 1) s = r
                andalso RS.pvs d (~inf - 1) (inf + 1) s = r
                andalso RS.idab d s = r
              end) roots)
      (* Oracle: plain minimax over INF - plies for a win in that many plies. *)
      fun oracle 0 s = (MateGame.eval s, NONE)
        | oracle d s =
            if MateGame.terminal s then (MateGame.eval s, NONE)
            else
              List.foldl
                (fn (m, (best, bm)) =>
                   let
                     val c = #1 (oracle (d - 1) (MateGame.apply s m))
                     val v = if c > inf - 100 then ~ (c - 1)
                             else if c < 100 - inf then ~ (c + 1)
                             else ~ c
                   in
                     if not (isSome bm) orelse v > best then (v, SOME m)
                     else (best, bm)
                   end)
                (MateGame.eval s, NONE) (MateGame.moves s)
      val () = check "mateSearch agrees with a brute-force oracle"
        (List.all
           (fn s as (d, _) =>
              List.all
                (fn depth =>
                   let
                     val (v, m) = oracle depth s
                     val {score, plies, move} = MS.mateSearch depth s
                   in
                     move = m andalso MS.bestMove depth s = m
                     andalso score = #1 (MS.negamax depth s)
                     andalso (case plies of
                                NONE => score = v
                              | SOME n => Int.abs v = inf - n
                                          andalso (v > 0) = (score > 0))
                   end) (List.tabulate (d, fn i => i + 1))) roots)
      (* Exact inside the window, otherwise a bound on the right side. *)
      fun sound search =
        List.all
          (fn (alpha, beta) =>
             List.all
               (fn s as (d, _) =>
                  let
                    val v = #1 (RS.negamax d s)
                    val w = #1 (search d alpha beta s)
                  in
                    if v <= alpha then v <= w andalso w <= alpha
                    else if v >= beta then beta <= w andalso w <= v
                    else v = w
                  end) roots)
          [(0, 1), (~50, 50), (~2, 3), (999000, 999001), (~999001, ~999000),
           (inf - 1, inf), (~inf, 1 - inf), (~inf, inf)]
      val () = check "alphaBeta window bounds" (sound RS.alphaBeta)
      val () = check "pvs window bounds" (sound RS.pvs)
    in
      Harness.run ()
    end

  val run = runAll
end
