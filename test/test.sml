(* test.sml — tests for sml-gametree.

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

  (* eval is from the point of view of the side to move in the state it is
     given, as the negamax convention requires. A leaf is worth its table
     value to the side to move at the leaf; the search negates it once per
     ply on the way up. *)
  fun eval (0, i) = leafVal i
    | eval _ = 0   (* a state still in play, reached when the depth runs out *)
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

(* ====================================================================== *)
(* Games and checks for the instrumented searches, the transposition table,
   move ordering, extra turns and quiescence.                              *)

(* A game with everything the extra functors ask for apart from the hooks
   that the checks supply themselves. *)
signature EQ_GAME =
sig
  include HASHED_GAME
  val sameMove  : move * move -> bool
  val moveIndex : move -> int
end

(* ---- RandomGame again; the hash is negative for most states ---- *)
structure RandomEq : EQ_GAME =
struct
  open RandomGame
  fun hash (d, s) = d * 31 + s - 5000
  fun same (a : state, b) = a = b
  fun sameMove (a : move, b) = a = b
  fun moveIndex (m : move) = m - 2
end

(* ---- the same with every state in one slot of the table ---- *)
structure RandomClash : HASHED_GAME =
struct
  open RandomEq
  fun hash (_ : state) = ~7
end

(* ---- 3x3 tic-tac-toe. A state is (cells of the side to move, cells of the
   other side) as bit masks, so only the second can hold a line. ---- *)
structure TicTacToe : EQ_GAME =
struct
  type state = int * int
  type move  = int
  val lines = [7, 56, 448, 73, 146, 292, 273, 84]
  fun has (b, m) = Word.andb (Word.fromInt b, Word.fromInt m) = Word.fromInt m
  fun pow2 0 = 1
    | pow2 n = 2 * pow2 (n - 1)
  fun won b = List.exists (fn l => has (b, l)) lines
  fun terminal (a, b) = won b orelse a + b = 511
  fun moves (s as (a, b)) =
    if terminal s then []
    else List.filter (fn i => not (has (a + b, pow2 i)))
                     [0, 1, 2, 3, 4, 5, 6, 7, 8]
  fun apply (a, b) m = (b, a + pow2 m)
  fun eval (_, b) = if won b then ~1000000 else 0
  fun hash (a, b) = a * 512 + b
  fun same (x : state, y) = x = y
  fun sameMove (x : move, y) = x = y
  fun moveIndex (m : move) = m
end

(* ---- Nim: take any number from one heap, taking the last object wins.
   A move is (heap, number taken). ---- *)
structure Nim : EQ_GAME =
struct
  type state = int list
  type move  = int * int
  fun terminal s = List.all (fn h => h = 0) s
  fun moves s =
    let
      fun heap _ [] = []
        | heap i (h :: hs) =
            List.tabulate (h, fn k => (i, k + 1)) @ heap (i + 1) hs
    in
      heap 0 s
    end
  fun apply s (i, k) =
    let
      fun go _ [] = []
        | go j (h :: hs) = (if j = i then h - k else h) :: go (j + 1) hs
    in
      go 0 s
    end
  fun eval s = if terminal s then ~1000000 else 0
  fun hash s = List.foldl (fn (h, acc) => acc * 7 + h) 1 s
  fun same (x : state, y) = x = y
  fun sameMove (x : move, y) = x = y
  fun moveIndex (i, k) = i * 8 + k
end

(* ---- connect-3 on a 4x4 board with gravity; a move is a column. Cell
   (column c, row r) is bit 4c + r. ---- *)
structure Connect3 : EQ_GAME =
struct
  type state = int * int     (* side to move, other side *)
  type move  = int
  fun has (b, m) = Word.andb (Word.fromInt b, Word.fromInt m) = Word.fromInt m
  fun pow2 0 = 1
    | pow2 n = 2 * pow2 (n - 1)
  fun bit (c, r) = pow2 (4 * c + r)
  fun inside x = 0 <= x andalso x < 4
  val lines =
    List.concat
      (List.tabulate
         (16, fn i =>
            let val (c, r) = (i div 4, i mod 4)
            in
              List.mapPartial
                (fn (dc, dr) =>
                   if inside (c + 2 * dc) andalso inside (r + 2 * dr)
                   then SOME (bit (c, r) + bit (c + dc, r + dr)
                              + bit (c + 2 * dc, r + 2 * dr))
                   else NONE)
                [(1, 0), (0, 1), (1, 1), (1, ~1)]
            end))
  fun won b = List.exists (fn l => has (b, l)) lines
  fun height occ c =
    List.length (List.filter (fn r => has (occ, bit (c, r))) [0, 1, 2, 3])
  fun terminal (a, b) = won b orelse a + b = 65535
  fun moves (s as (a, b)) =
    if terminal s then []
    else List.filter (fn c => height (a + b) c < 4) [0, 1, 2, 3]
  fun apply (a, b) c = (b, a + bit (c, height (a + b) c))
  (* cells held in the two middle columns *)
  fun centre x =
    List.length (List.filter (fn i => has (x, pow2 i))
                             [4, 5, 6, 7, 8, 9, 10, 11])
  fun eval (a, b) = if won b then ~1000000 else centre a - centre b
  fun hash (a, b) = (a * 31 + b) mod 65521
  fun same (x : state, y) = x = y
  fun sameMove (x : move, y) = x = y
  fun moveIndex (m : move) = m
end

(* ---- the stalling game and the coin pile, with the extra hooks ---- *)
structure StallEq : EQ_GAME =
struct
  open StallGame
  fun same (a : state, b) = a = b
  fun sameMove (a : move, b) = a = b
  fun moveIndex Stall = 0
    | moveIndex Take = 1
    | moveIndex Back = 2
end

structure PileEq : EQ_GAME =
struct
  open PileGame
  fun same (a : state, b) = a = b
  fun sameMove (a : move, b) = a = b
  fun moveIndex (m : move) = m
end

(* ---- uniform tree: (branching, plies left, index) ---- *)
structure UniformGame : GAME =
struct
  type state = int * int * int
  type move  = int
  fun hash (_, d, i) = d * 100003 + i
  fun moves (b, d, _) = if d = 0 then [] else List.tabulate (b, fn m => m)
  fun apply (b, d, i) m = (b, d - 1, (i * b + m) mod 100003)
  fun terminal (_, d, _) = d = 0
  fun eval (_, _, i) = (i * 37) mod 19 - 9
end

(* ---- every move m adds m to the mover's score, so the last move listed is
   always the best one: the natural order is worst first. A state is (plies
   left, balance for the side to move). ---- *)
structure WorstFirst : EQ_GAME =
struct
  type state = int * int
  type move  = int
  fun hash (d, v) = d * 1000 + v
  fun moves (d, _) = if d = 0 then [] else [0, 1, 2, 3]
  fun apply (d, v) m = (d - 1, ~ (v + m))
  fun terminal (d, _) = d = 0
  fun eval (_, v) = v
  fun same (a : state, b) = a = b
  fun sameMove (a : move, b) = a = b
  fun moveIndex (m : move) = m
end

(* ---- an explicit tree in which each node names its mover; a leaf is
   worth its number to player 0 ---- *)
datatype turnTree = TLeaf of int * int | TNode of int * turnTree list
structure TurnTree : TURN_GAME =
struct
  type state = turnTree
  type move  = int
  fun mover (TLeaf (p, _)) = p
    | mover (TNode (p, _)) = p
  fun hash _ = 0
  fun moves (TLeaf _) = []
    | moves (TNode (_, ts)) = List.tabulate (length ts, fn i => i)
  fun apply (TNode (_, ts)) m = List.nth (ts, m)
    | apply t _ = t
  fun terminal (TLeaf _) = true
    | terminal _ = false
  fun eval (TLeaf (p, v)) = if p = 0 then v else ~v
    | eval _ = 0
  fun sameMover (a, b) = mover a = mover b
end

(* ---- pseudo-random trees in which the mover changes on two moves out of
   three: (plies left, seed, mover) ---- *)
structure TurnRandom =
struct
  type state = int * int * int
  type move  = int
  fun hash (_, s, _) = s
  fun moves (_, s, _) = List.tabulate (s mod 4, fn i => i)
  fun apply (d, s, p) m =
    let val s' = (s * 131 + m * 4001 + 17) mod 10007
    in (d - 1, s', if s' mod 3 = 0 then p else 1 - p) end
  fun terminal (d, s, _) = d = 0 orelse s mod 11 = 0
  (* the worth of a state to player 0 *)
  val scores = Vector.fromList
    [~1000000, 1000000, ~1000000, 1000000, 0, 1, ~1, 50, ~50,
     999999, ~999999, 999000, ~999000, 2, ~2, 3, ~3]
  fun worth (_, s, _) = Vector.sub (scores, s div 11 mod 17)
  fun eval (st as (_, _, p)) = if p = 0 then worth st else ~ (worth st)
  fun sameMover ((_, _, p) : state, (_, _, q) : state) = p = q
end

(* ---- an exchange on one square. `chain` lists what each capture in turn
   wins; a state is (balance for the side to move, chain, quiet moves left).
   Capturing is the only noisy move. ---- *)
datatype exchangeMove = Capture | Wait
structure Exchange : NOISY_GAME =
struct
  type state = int * int list * int
  type move  = exchangeMove
  fun hash (b, _, q) = b * 10 + q
  fun terminal (_, chain, q) = null chain andalso q = 0
  fun noisy (_, [], _) = []
    | noisy _ = [Capture]
  fun moves (s as (_, _, q)) = noisy s @ (if q > 0 then [Wait] else [])
  fun apply (b, g :: chain, q) Capture = (~ (b + g), chain, q)
    | apply (b, chain, q) _ = (~b, chain, q - 1)
  fun eval (b, _, _) = b
end

(* ---- RandomGame where the odd-numbered moves are the noisy ones ---- *)
structure RandomNoisy : NOISY_GAME =
struct
  open RandomGame
  fun noisy s = List.filter (fn m => m mod 2 = 1) (moves s)
end

(* ---- every search on one game, checked against negamax ---- *)
functor Agree (G : EQ_GAME) =
struct
  structure S = GameTreeSearch (G)
  structure T = GameTreeSearchTT (G)
  structure O = GameTreeSearchOrdered
    (struct open G fun order (_ : state) (ms : move list) = ms end)
  structure R = GameTreeSearchOrdered
    (struct open G fun order (_ : state) (ms : move list) = List.rev ms end)
  structure U = GameTreeSearchTurns
    (struct open G fun sameMover (_ : state * state) = false end)
  structure Q = GameTreeSearchQuiet
    (struct open G fun noisy (_ : state) : move list = [] end)

  val inf = S.INF
  val small = T.newTable 5
  val big = T.newTable 4099

  fun sameOpt (NONE, NONE) = true
    | sameOpt (SOME a, SOME b) = G.sameMove (a, b)
    | sameOpt _ = false

  fun legal s m = List.exists (fn x => G.sameMove (x, m)) (G.moves s)

  (* m is a move that achieves the value v of s at this depth *)
  fun optimal depth s _ NONE =
        depth <= 0 orelse G.terminal s orelse null (G.moves s)
    | optimal depth s v (SOME m) =
        depth >= 1 andalso not (G.terminal s) andalso legal s m
        andalso ~ (#1 (S.negamax (depth - 1) (G.apply s m))) = v

  (* the line is legal, starts with `best`, and the state it leads to has the
     score (negated once per ply) as its value at the depth that is left *)
  fun pvOK depth s (r : S.result) =
    let
      fun walk st d sign [] = sign * #1 (S.negamax d st) = #score r
        | walk st d sign (m :: ms) =
            d >= 1 andalso not (G.terminal st) andalso legal st m
            andalso walk (G.apply st m) (d - 1) (~sign) ms
    in
      walk s depth 1 (#pv r)
      andalso sameOpt (#best r, case #pv r of [] => NONE | m :: _ => SOME m)
    end

  (* the names of the searches that disagree with negamax at (depth, s) *)
  fun failures depth s =
    let
      val (v, m) = S.negamax depth s
      val d1 = Int.max (depth, 1)
      val (vi, mi) = S.negamax d1 s
      val (a, b) = (~inf - 1, inf + 1)
      fun named name ok = if ok then [] else [name]
      fun pair name (x, mx) = named name (x = v andalso sameOpt (mx, m))
      fun pairI name (x, mx) = named name (x = vi andalso sameOpt (mx, mi))
      (* same score, a sound line and a best move *)
      fun res name (r : S.result) =
        named name (#score r = v andalso pvOK depth s r
                    andalso optimal depth s v (#best r)
                    andalso #depth r = Int.max (depth, 0))
      fun resI name (r : S.result) =
        named name (#score r = vi andalso pvOK d1 s r
                    andalso optimal d1 s vi (#best r) andalso #depth r = d1)
      (* and the very move negamax returns *)
      fun exact name (r : S.result) =
        res name r @ named (name ^ " move") (sameOpt (#best r, m))
      fun exactI name (r : S.result) =
        resI name r @ named (name ^ " move") (sameOpt (#best r, mi))
      val full = S.searchFull depth s
      val pruned = S.search {depth = depth, alpha = a, beta = b} s
      fun dp w = S.deepen {maxDepth = depth, maxNodes = NONE, window = w} s
      fun tab t = {depth = depth, alpha = a, beta = b}
    in
      List.concat
        [pair "alphaBeta" (S.alphaBeta depth a b s),
         pair "pvs" (S.pvs depth a b s),
         pairI "idab" (S.idab depth s),
         exact "searchFull" full,
         exact "search" pruned,
         named "search nodes" (#nodes pruned <= #nodes full
                               andalso #cutoffs full = 0),
         exactI "deepen" (dp NONE),
         exactI "deepen window 1" (dp (SOME 1)),
         exactI "deepen window 3" (dp (SOME 3)),
         exactI "deepen window 0" (dp (SOME 0)),
         exactI "idabBudget"
           (S.idabBudget {maxDepth = depth, maxNodes = 100000000} s),
         named "tt alphaBeta small" (#1 (T.alphaBeta small depth a b s) = v),
         named "tt pvs small" (#1 (T.pvs small depth a b s) = v),
         named "tt pvs big" (#1 (T.pvs big depth a b s) = v),
         named "tt idab" (#1 (T.idab big depth s) = vi),
         res "tt search small" (T.search small (tab ()) s),
         res "tt search big" (T.search big (tab ()) s),
         resI "tt deepen small" (T.deepen small depth s),
         resI "tt deepen big" (T.deepen big depth s),
         res "ordered search"
           (O.search {depth = depth, alpha = a, beta = b} s),
         res "reversed search"
           (R.search {depth = depth, alpha = a, beta = b} s),
         resI "ordered deepen" (O.deepen depth s),
         resI "reversed deepen" (R.deepen depth s),
         pair "turns negamax" (U.negamax depth s),
         pair "turns alphaBeta" (U.alphaBeta depth a b s),
         pairI "turns idab" (U.idab depth s),
         exact "turns search"
           (U.search {depth = depth, alpha = a, beta = b} s),
         exact "turns searchFull" (U.searchFull depth s),
         exact "quiet search"
           (Q.search {depth = depth, maxPly = 3, alpha = a, beta = b} s),
         exact "quiet searchFull"
           (Q.searchFull {depth = depth, maxPly = 3} s)]
    end

  (* every state within `plies` moves of s, repeats included *)
  fun reach 0 s = [s]
    | reach plies s =
        s :: List.concat (List.map (fn m => reach (plies - 1) (G.apply s m))
                                   (G.moves s))

  (* "" when every search agrees on every state at every depth given *)
  fun report depths states =
    let
      fun first [] = ""
        | first ((d, s) :: rest) =
            case failures d s of
              [] => first rest
            | names => "depth " ^ Int.toString d ^ ": "
                       ^ String.concatWith ", " names
    in
      first (List.concat
               (List.map (fn s => List.map (fn d => (d, s)) depths) states))
    end
end

structure RandomA = Agree (RandomEq)
structure TicA = Agree (TicTacToe)
structure NimA = Agree (Nim)
structure C3A = Agree (Connect3)
structure StallA = Agree (StallEq)
structure PileA = Agree (PileEq)
structure WorstA = Agree (WorstFirst)

structure US = GameTreeSearch (UniformGame)
structure ClashT = GameTreeSearchTT (RandomClash)
structure TTS = GameTreeSearchTurns (TurnTree)
structure TRS = GameTreeSearchTurns (TurnRandom)
structure XS = GameTreeSearch (Exchange)
structure XQ = GameTreeSearchQuiet (Exchange)
structure NQ = GameTreeSearchQuiet (RandomNoisy)
structure RT = RandomA.T
structure PlainTurns = GameTreeSearch (TurnTree)

structure MoreTests =
struct
  open Harness

  val inf = 1000000

  fun run () =
    let
      (* ---- what the first suite left out ---- *)
      val () = section "existing searches: more cases"
      val () = checkInt "INF = 1000000" (1000000, TS.INF)
      val () = check "bestMove 0 on a state in play searches one ply"
                 (TS.bestMove 0 (2, 0) = TS.bestMove 1 (2, 0)
                  andalso isSome (TS.bestMove 0 (2, 0)))
      val () = check "idab n = alphaBeta n, n = 1..5"
                 (List.all (fn n => TS.idab n (5, 0)
                                    = TS.alphaBeta n (~inf) inf (5, 0))
                           [1, 2, 3, 4, 5])
      val () = check "idab 0 = idab 1" (TS.idab 0 (3, 0) = TS.idab 1 (3, 0))
      val () = check "forced game: all searches"
                 (List.all (fn r => r = (~42, SOME ()))
                    [FS.alphaBeta 3 (~inf) inf 3, FS.pvs 3 (~inf) inf 3,
                     FS.idab 3 3])
      val () = check "terminal game: all searches"
                 (List.all (fn r => r = (17, NONE))
                    [CS.alphaBeta 5 (~inf) inf 5, CS.pvs 5 (~inf) inf 5,
                     CS.idab 5 5])

      (* ---- search, searchFull ---- *)
      val () = section "search, searchFull: principal variation and counters"
      val r2 = TS.search {depth = 2, alpha = ~inf, beta = inf} (2, 0)
      val () = checkInt "2-ply score" (3, #score r2)
      val () = checkIntList "2-ply pv" ([0, 0], #pv r2)
      val () = check "2-ply best" (#best r2 = SOME 0)
      val () = checkInt "2-ply depth" (2, #depth r2)
      (* leaves 3 5 | 2 9: the second subtree is cut after its first leaf *)
      val () = checkInt "2-ply nodes" (6, #nodes r2)
      val () = checkInt "2-ply cutoffs" (1, #cutoffs r2)
      val f2 = TS.searchFull 2 (2, 0)
      val () = checkInt "full 2-ply nodes" (7, #nodes f2)
      val () = checkInt "full 2-ply cutoffs" (0, #cutoffs f2)
      val () = checkIntList "full 2-ply pv" ([0, 0], #pv f2)
      val r3 = TS.search {depth = 3, alpha = ~inf, beta = inf} (3, 0)
      val () = checkInt "3-ply score" (~2, #score r3)
      val () = checkIntList "3-ply pv" ([1, 1, 1], #pv r3)
      val r0 = TS.search {depth = 0, alpha = ~inf, beta = inf} (2, 0)
      val () = check "depth 0: one node, no line"
                 (#score r0 = 0 andalso #nodes r0 = 1 andalso null (#pv r0)
                  andalso #best r0 = NONE andalso #depth r0 = 0)
      val rn = TS.searchFull ~3 (2, 0)
      val () = check "negative depth is depth 0"
                 (#score rn = 0 andalso #nodes rn = 1 andalso #depth rn = 0)
      val rs = StuckS.search {depth = 4, alpha = ~inf, beta = inf} 7
      val () = check "state without moves"
                 (#score rs = 7 andalso #best rs = NONE andalso #nodes rs = 1)
      (* a bound outside the window still comes with the refuting line *)
      val rb = TS.search {depth = 2, alpha = ~inf, beta = 1} (2, 0)
      val () = check "fail high: cutoff at the root"
                 (#score rb >= 1 andalso #cutoffs rb >= 1
                  andalso #best rb = SOME 0)
      (* (b^(d+1) - 1) / (b - 1) states in a uniform tree *)
      fun power (_, 0) = 1
        | power (b, d) = b * power (b, d - 1)
      val () = check "searchFull nodes on uniform trees"
        (List.all
           (fn b =>
              List.all
                (fn d =>
                   #nodes (US.searchFull d (b, d, 1))
                   = (power (b, d + 1) - 1) div (b - 1)
                   andalso #nodes (US.searchFull (d + 2) (b, d, 1))
                           = #nodes (US.searchFull d (b, d, 1)))
                [0, 1, 2, 3, 4, 5])
           [2, 3, 4])
      val () = check "search visits fewer nodes and agrees"
        (List.all
           (fn b =>
              let
                val s = (b, 5, 1)
                val full = US.searchFull 5 s
                val cut = US.search {depth = 5, alpha = ~inf, beta = inf} s
              in
                #score full = #score cut andalso #pv full = #pv cut
                andalso #nodes cut < #nodes full andalso #cutoffs cut > 0
              end)
           [2, 3, 4])

      (* ---- deepen, idabBudget ---- *)
      val () = section "deepen, idabBudget"
      val roots = List.tabulate (400, fn i => (1 + i mod 6, i * 25 + 3))
      fun sameAsIdab w =
        List.all
          (fn s as (d, _) =>
             let val r = RS.deepen {maxDepth = d, maxNodes = NONE, window = w} s
             in (#score r, #best r) = RS.idab d s andalso #depth r = d end)
          roots
      val () = check "no window: score and move of idab" (sameAsIdab NONE)
      val () = check "window 1: score and move of idab" (sameAsIdab (SOME 1))
      val () = check "window 2: score and move of idab" (sameAsIdab (SOME 2))
      val () = check "window 60: score and move of idab" (sameAsIdab (SOME 60))
      val () = check "window 2000000: score and move of idab"
                 (sameAsIdab (SOME 2000000))
      val () = check "scores outside +-INF"
                 (let val r = WideS.deepen {maxDepth = 1, maxNodes = NONE,
                                            window = SOME 1} 0
                  in (#score r, #best r) = WideS.negamax 1 0 end)
      val () = check "maxDepth 0 searches one ply"
                 (let val r = TS.deepen {maxDepth = 0, maxNodes = NONE,
                                         window = NONE} (3, 0)
                  in (#score r, #best r) = TS.idab 1 (3, 0)
                     andalso #depth r = 1 end)
      val () = check "terminal root"
                 (let val r = CS.idabBudget {maxDepth = 4, maxNodes = 50} 5
                  in #score r = 17 andalso #best r = NONE andalso null (#pv r)
                     andalso #nodes r = 1 end)
      val b0 = US.idabBudget {maxDepth = 6, maxNodes = 0} (3, 6, 1)
      val () = check "budget 0: static value, first move, depth 0"
                 (#score b0 = UniformGame.eval (3, 6, 1)
                  andalso #best b0 = SOME 0 andalso #pv b0 = [0]
                  andalso #depth b0 = 0 andalso #nodes b0 = 0)
      val () = check "budget 0 at a terminal state: no move"
                 (#best (CS.idabBudget {maxDepth = 4, maxNodes = 0} 5) = NONE)
      val () = check "negative budget is budget 0"
                 (US.idabBudget {maxDepth = 6, maxNodes = ~5} (3, 6, 1) = b0)
      (* every budget: the result is that of idab at the depth reported *)
      val whole = US.deepen {maxDepth = 6, maxNodes = NONE, window = NONE}
                            (3, 6, 1)
      val budgets = List.tabulate (60, fn i => i * 7 + 1)
                    @ [#nodes whole - 1, #nodes whole, #nodes whole + 1]
      val results =
        List.map (fn k => (k, US.idabBudget {maxDepth = 6, maxNodes = k}
                                            (3, 6, 1))) budgets
      val () = check "budget: result of the last completed depth"
        (List.all
           (fn (k, r : US.result) =>
              #nodes r <= k
              andalso (if #depth r = 0 then #best r = SOME 0
                       else (#score r, #best r) = US.idab (#depth r) (3, 6, 1))
              andalso (if k < #nodes whole
                       then #nodes r = k andalso #depth r < 6
                       else r = whole))
           results)
      val () = check "budget: depth never falls as the budget grows"
        (let
           fun rising (a :: (rest as b :: _)) = a <= b andalso rising rest
             | rising _ = true
         in
           rising (List.map (fn (_, r : US.result) => #depth r) results)
         end)
      val () = check "budget: depths 0 to 6 all occur"
        (List.all
           (fn d => List.exists (fn (_, r : US.result) => #depth r = d) results)
           [0, 1, 2, 3, 4, 5, 6])
      (* deepest line first: an iteration costs no more than a fresh search *)
      val () = check "worst-first game: fewer nodes than separate searches"
        (let
           val s = (6, 0)
           val r = WorstA.S.deepen {maxDepth = 6, maxNodes = NONE,
                                    window = NONE} s
           val separate =
             List.foldl
               (fn (d, acc) =>
                  acc + #nodes (WorstA.S.search
                                  {depth = d, alpha = ~inf, beta = inf} s))
               0 [1, 2, 3, 4, 5, 6]
         in
           #nodes r < separate andalso #score r = #1 (WorstA.S.negamax 6 s)
         end)

      (* ---- every search against negamax ---- *)
      val () = section "all searches agree with negamax"
      val some = List.tabulate (150, fn i => (1 + i mod 6, i * 67 + 3))
      val () = checkString "pseudo-random trees, own depth"
                 ("", List.foldl
                        (fn (s as (d, _), acc) =>
                           if acc <> "" then acc else RandomA.report [d] [s])
                        "" some)
      val () = checkString "pseudo-random trees, depths 0, 2 and ~1"
                 ("", RandomA.report [0, 2, ~1] some)
      val () = checkString "stalling game (a cycle), depths 0..7"
                 ("", StallA.report [0, 1, 2, 3, 4, 5, 6, 7] [0, 1, 2])
      val () = checkString "coin pile, depths 0..8"
                 ("", PileA.report [0, 1, 2, 3, 4, 5, 6, 7, 8]
                        [0, 1, 2, 3, 4, 5, 6, 7, 8, 9])
      val () = checkString "worst-first game"
                 ("", WorstA.report [1, 2, 3, 4, 5] [(5, 0), (5, 3), (4, ~2)])

      (* ---- transposition table ---- *)
      val () = section "transposition table"
      val t = RT.newTable 64
      val () = checkInt "slots" (64, RT.slots t)
      val () = checkInt "a new table is empty" (0, RT.entries t)
      val () = checkInt "newTable 0 has one slot" (1, RT.slots (RT.newTable 0))
      val () = checkInt "newTable ~3 has one slot"
                 (1, RT.slots (RT.newTable ~3))
      (* a root with a tree worth storing *)
      val probe =
        List.foldl
          (fn (s, best) =>
             if #nodes (RS.searchFull 6 s) > #nodes (RS.searchFull 6 best)
             then s else best)
          (6, 3) (List.map (fn (_, seed) => (6, seed)) roots)
      val first = RT.search t {depth = 6, alpha = ~inf - 1, beta = inf + 1}
                            probe
      val again = RT.search t {depth = 6, alpha = ~inf - 1, beta = inf + 1}
                            probe
      val () = check "entries stored, at most two per slot"
                 (RT.entries t > 0 andalso RT.entries t <= 128)
      val () = check "second search is answered from the table"
                 (#nodes first > 1 andalso #nodes again = 1
                  andalso #score again = #score first
                  andalso #best again = #best first)
      val () = RT.clear t
      val () = checkInt "clear" (0, RT.entries t)
      val () = check "after clear the search runs again"
                 (#nodes (RT.search t {depth = 6, alpha = ~inf - 1,
                                       beta = inf + 1} probe)
                  = #nodes first)
      (* one table for every window, depth and root: exact inside the window,
         a bound on the right side outside *)
      val windows =
        [(0, 1), (~50, 50), (~2, 3), (999000, 999001), (~999001, ~999000),
         (inf - 1, inf), (~inf, 1 - inf), (~inf, inf), (~inf - 1, inf + 1),
         (1, 2), (~1, 0), (49, 51)]
      fun sound negamax search =
        List.all
          (fn (alpha, beta) =>
             List.all
               (fn s as (d, _) =>
                  let
                    val v = #1 (negamax d s)
                    val w = #1 (search d alpha beta s)
                  in
                    if v <= alpha then v <= w andalso w <= alpha
                    else if v >= beta then beta <= w andalso w <= v
                    else v = w
                  end) roots)
          windows
      val () = List.app
        (fn n =>
           let val shared = RT.newTable n
               val label = " (" ^ Int.toString n ^ " slots)"
           in
             check ("alphaBeta window bounds, shared table" ^ label)
               (sound RS.negamax (RT.alphaBeta shared));
             check ("pvs window bounds, same table" ^ label)
               (sound RS.negamax (RT.pvs shared));
             check ("table within its size" ^ label)
               (RT.entries shared <= 2 * n)
           end)
        [1, 3, 64, 4099]
      val clash = ClashT.newTable 16
      val () = check "every state in one slot: still exact"
                 (sound RS.negamax (ClashT.alphaBeta clash)
                  andalso sound RS.negamax (ClashT.pvs clash)
                  andalso ClashT.entries clash <= 2)
      (* a best move, whatever the table held *)
      val () = check "the move returned is a best move"
        (let val shared = RT.newTable 37
         in
           List.all
             (fn s as (d, _) =>
                let val v = #1 (RS.negamax d s)
                    fun good (w, m) =
                      w = v andalso RandomA.optimal d s v m
                in
                  good (RT.pvs shared d (~inf - 1) (inf + 1) s)
                  andalso good (RT.alphaBeta shared d (~inf - 1) (inf + 1) s)
                  andalso good (RT.idab shared d s)
                end) roots
         end)
      (* bounds left by narrow searches of the same root must not spoil the
         move of the full-window search that follows, even when a search to
         another depth has left a different move to try first *)
      val () = check "a best move after narrow-window searches of the root"
        (List.all
           (fn n =>
              let val shared = RT.newTable n
              in
                List.all
                  (fn s as (d, _) =>
                     let
                       val v = #1 (RS.negamax d s)
                       fun good (w, m) =
                         w = v andalso RandomA.optimal d s v m
                     in
                       List.all
                         (fn (alpha, beta) =>
                            (ignore (RT.alphaBeta shared (d + 1) (~inf - 1)
                                                  (inf + 1) s);
                             ignore (RT.alphaBeta shared d alpha beta s);
                             good (RT.alphaBeta shared d (~inf - 1) (inf + 1) s)
                             andalso
                             (ignore (RT.pvs shared d alpha beta s);
                              RT.clear shared;
                              ignore (RT.pvs shared (d + 2) alpha beta s);
                              ignore (RT.pvs shared d alpha beta s);
                              good (RT.pvs shared d (~inf - 1) (inf + 1) s))))
                         windows
                     end) roots
              end)
           [2, 211])
      val () = check "depth 0 and below: eval, nothing stored"
        (let val e = RT.newTable 8
         in
           RT.alphaBeta e 0 (~inf) inf probe = (RandomGame.eval probe, NONE)
           andalso RT.pvs e ~2 (~inf) inf probe
                   = (RandomGame.eval probe, NONE)
           andalso RT.entries e = 0
         end)
      (* transpositions: Nim positions recur along different move orders *)
      val nimTable = NimA.T.newTable 4099
      val heaps = [3, 4, 5]
      val nimPlain = NimA.S.search {depth = 12, alpha = ~inf, beta = inf} heaps
      val nimTT = NimA.T.search nimTable {depth = 12, alpha = ~inf, beta = inf}
                                heaps
      val () = check "Nim 3-4-5: same value, fewer nodes with the table"
                 (#score nimTT = #score nimPlain
                  andalso #nodes nimTT < #nodes nimPlain)
      val () = check "Nim 3-4-5: the line from the table is sound"
                 (NimA.pvOK 12 heaps nimTT andalso length (#pv nimTT) >= 1)
      val nimDeep = NimA.T.deepen (NimA.T.newTable 4099) 12 heaps
      val () = check "Nim 3-4-5: deepen with a table"
                 (#score nimDeep = #score nimPlain andalso #depth nimDeep = 12
                  andalso NimA.optimal 12 heaps (#score nimDeep) (#best nimDeep))

      (* ---- move ordering ---- *)
      val () = section "move ordering"
      val wf = (7, 0)
      val window = {depth = 7, alpha = ~inf, beta = inf}
      val plain = WorstA.S.search window wf
      val killers = WorstA.O.search window wf
      val static = WorstA.R.search window wf
      val () = check "same score with and without ordering"
                 (#score plain = #score killers andalso #score plain = #score static)
      val () = check "killers and history cut nodes on a worst-first tree"
                 (#nodes killers < #nodes plain)
      val () = check "a good static order cuts more"
                 (#nodes static < #nodes killers)
      val () = checkIntList "best line: always the last move"
                 ([3, 3, 3, 3, 3, 3, 3], #pv static)
      val od = WorstA.O.deepen 7 wf
      val () = check "deepen: same score, depth reported"
                 (#score od = #score plain andalso #depth od = 7)
      val () = check "deepen: cheaper than seven separate plain searches"
                 (#nodes od
                  < List.foldl
                      (fn (d, acc) =>
                         acc + #nodes (WorstA.S.search
                                         {depth = d, alpha = ~inf, beta = inf}
                                         wf))
                      0 [1, 2, 3, 4, 5, 6, 7])
      val () = check "narrow windows: bounds on the right side"
        (List.all
           (fn (alpha, beta) =>
              List.all
                (fn s as (d, _) =>
                   let
                     val v = #1 (RS.negamax d s)
                     fun ok w = if v <= alpha then v <= w andalso w <= alpha
                                else if v >= beta then beta <= w andalso w <= v
                                else v = w
                     val q = {depth = d, alpha = alpha, beta = beta}
                   in
                     ok (#score (RandomA.O.search q s))
                     andalso ok (#score (RandomA.R.search q s))
                   end) roots)
           windows)
      val () = check "depth 0 and negative depth"
                 (#score (WorstA.O.search {depth = 0, alpha = ~inf, beta = inf}
                                          (3, 5)) = 5
                  andalso #nodes (WorstA.O.search
                                    {depth = ~4, alpha = ~inf, beta = inf}
                                    (3, 5)) = 1
                  andalso #depth (WorstA.O.deepen 0 (3, 5)) = 1)

      (* ---- extra turns ---- *)
      val () = section "extra turns"
      (* Player 0 to move. Move 0 keeps the turn: max (3, 1) = 3. Move 1
         hands over: player 1 picks min (5, 2) = 2. So 3 by move 0, then 0. *)
      val again0 = TNode (0, [TLeaf (1, 3), TLeaf (1, 1)])
      val reply1 = TNode (1, [TLeaf (0, 5), TLeaf (0, 2)])
      val tree = TNode (0, [again0, reply1])
      val () = check "negamax: hand-computed value"
                 (TTS.negamax 2 tree = (3, SOME 0))
      val () = check "alphaBeta" (TTS.alphaBeta 2 (~inf) inf tree = (3, SOME 0))
      val () = check "idab" (TTS.idab 2 tree = (3, SOME 0))
      val tr = TTS.search {depth = 2, alpha = ~inf, beta = inf} tree
      val () = checkIntList "search: line" ([0, 0], #pv tr)
      val () = checkInt "search: nodes" (7, #nodes (TTS.searchFull 2 tree))
      (* player 1 to move twice, then player 0: worth to player 0 is
         min (max (4, 6), max (1, 9), 7) = 6 *)
      val tree1 = TNode (1, [TNode (0, [TLeaf (1, 4), TLeaf (1, 6)]),
                             TNode (1, [TLeaf (0, 9), TLeaf (0, 7)]),
                             TNode (0, [TLeaf (1, 1), TLeaf (1, 9)])])
      (* move 0: player 0 answers, max (4, 6) = 6
         move 1: player 1 again, min (9, 7) = 7
         move 2: player 0 answers, max (1, 9) = 9; player 1 wants the least *)
      val () = check "the second player with an extra turn"
                 (TTS.negamax 2 tree1 = (~6, SOME 0)
                  andalso TTS.alphaBeta 2 (~inf) inf tree1 = (~6, SOME 0))
      (* the always-negating search gets the first tree wrong *)
      val () = check "GameTreeSearch on the same tree differs"
                 (#1 (PlainTurns.negamax 2 tree) <> 3)
      (* explicit two-player minimax: the worth to player 0 *)
      fun minimax depth (st as (_, _, p)) =
        if depth <= 0 orelse TurnRandom.terminal st then TurnRandom.worth st
        else
          case List.map (fn m => minimax (depth - 1) (TurnRandom.apply st m))
                        (TurnRandom.moves st) of
            [] => TurnRandom.worth st
          | v :: vs =>
              List.foldl (if p = 0 then Int.max else Int.min) v vs
      val turnRoots =
        List.tabulate (400, fn i => (1 + i mod 6, i * 25 + 3, i mod 2))
      fun toMover (_, _, p) v = if p = 0 then v else ~v
      val () = check "negamax agrees with two-player minimax"
        (List.all
           (fn st as (d, _, _) =>
              List.all
                (fn depth =>
                   #1 (TRS.negamax depth st) = toMover st (minimax depth st))
                [d, 2, 0]) turnRoots)
      val () = check "alphaBeta, idab and search agree with negamax"
        (List.all
           (fn st as (d, _, _) =>
              let val r = TRS.negamax d st
                  val q = TRS.search {depth = d, alpha = ~inf - 1,
                                      beta = inf + 1} st
              in
                TRS.alphaBeta d (~inf - 1) (inf + 1) st = r
                andalso TRS.idab d st = r
                andalso (#score q, #best q) = r
                andalso #nodes q <= #nodes (TRS.searchFull d st)
              end) turnRoots)
      val () = check "alphaBeta window bounds"
        (List.all
           (fn (alpha, beta) =>
              List.all
                (fn st as (d, _, _) =>
                   let
                     val v = #1 (TRS.negamax d st)
                     val w = #1 (TRS.alphaBeta d alpha beta st)
                   in
                     if v <= alpha then v <= w andalso w <= alpha
                     else if v >= beta then beta <= w andalso w <= v
                     else v = w
                   end) turnRoots)
           windows)
      (* the line replays to a leaf worth the score *)
      val () = check "search: the line ends in a state worth the score"
        (List.all
           (fn st as (d, _, _) =>
              let
                val q = TRS.search {depth = d, alpha = ~inf - 1,
                                    beta = inf + 1} st
                val last = List.foldl (fn (m, s) => TurnRandom.apply s m) st
                                      (#pv q)
              in
                toMover st (TurnRandom.worth last) = #score q
              end) turnRoots)

      (* ---- quiescence ---- *)
      val () = section "quiescence"
      (* Taking wins 1 and loses 9 to the recapture. *)
      val trap = (0, [1, 9], 2)
      val () = check "plain depth 1 takes the bait"
                 (XS.negamax 1 trap = (1, SOME Capture))
      val qr = XQ.search {depth = 1, maxPly = 8, alpha = ~inf, beta = inf} trap
      val () = check "quiescent depth 1 waits" (#best qr = SOME Wait)
      val () = checkInt "quiescent depth 1 score" (0, #score qr)
      (* one ply on, the plain search trusts the opponent's capture instead *)
      val () = check "plain depth 2 has the same trouble one ply later"
                 (XS.negamax 2 trap = (~1, SOME Wait))
      (* stand pat 0; capture 1, recapture 9 is worse; so 0 *)
      val q0 = XQ.quiesce {maxPly = 8, alpha = ~inf, beta = inf} trap
      val () = check "quiesce: stand pat"
                 (#score q0 = 0 andalso #best q0 = NONE andalso #depth q0 = 0)
      val win = (0, [5, 3, 1], 0)
      val qw = XQ.quiesce {maxPly = 8, alpha = ~inf, beta = inf} win
      (* I take 5. The opponent stands pat at -5, or takes 3 and loses 1 more
         for -3, which is better. So all three captures are made: +3. *)
      val () = check "quiesce: a winning exchange is played out"
                 (#score qw = 3 andalso #pv qw = [Capture, Capture, Capture])
      val () = checkInt "quiesce: ply cap 1 stops after my capture"
                 (5, #score (XQ.quiesce {maxPly = 1, alpha = ~inf, beta = inf}
                                        win))
      val () = checkInt "quiesce: ply cap 2"
                 (2, #score (XQ.quiesce {maxPly = 2, alpha = ~inf, beta = inf}
                                        win))
      val () = checkInt "quiesce: ply cap 0 is eval"
                 (0, #score (XQ.quiesce {maxPly = 0, alpha = ~inf, beta = inf}
                                        win))
      val () = check "quiesce: stand-pat cutoff"
                 (let val r = XQ.quiesce {maxPly = 8, alpha = ~10, beta = ~5}
                                         win
                  in #score r >= ~5 andalso #nodes r = 1 andalso #cutoffs r = 1
                  end)
      val () = check "maxPly 0: the plain search"
        (List.all
           (fn s as (d, _) =>
              let val r = NQ.search {depth = d, maxPly = 0, alpha = ~inf - 1,
                                     beta = inf + 1} s
              in (#score r, #best r) = RS.negamax d s end) roots)
      val deepRoots = List.tabulate (300, fn i => (7, i * 31 + 5))
      val () = check "search agrees with searchFull"
        (List.all
           (fn s =>
              List.all
                (fn (depth, plies) =>
                   let
                     val full = NQ.searchFull {depth = depth, maxPly = plies} s
                     val cut = NQ.search {depth = depth, maxPly = plies,
                                          alpha = ~inf - 1, beta = inf + 1} s
                   in
                     #score full = #score cut andalso #best full = #best cut
                     andalso #nodes cut <= #nodes full
                   end)
                [(0, 4), (1, 3), (2, 2), (3, 4), (2, 0), (4, 1)]) deepRoots)
      val () = check "search window bounds"
        (List.all
           (fn (alpha, beta) =>
              List.all
                (fn s =>
                   let
                     val v = #score (NQ.searchFull {depth = 2, maxPly = 3} s)
                     val w = #score (NQ.search {depth = 2, maxPly = 3,
                                                alpha = alpha, beta = beta} s)
                   in
                     if v <= alpha then v <= w andalso w <= alpha
                     else if v >= beta then beta <= w andalso w <= v
                     else v = w
                   end) deepRoots)
           windows)
      val () = check "quiesce agrees with search at depth 0"
        (List.all
           (fn s =>
              XQ.quiesce {maxPly = 5, alpha = ~inf, beta = inf} s
              = XQ.search {depth = 0, maxPly = 5, alpha = ~inf, beta = inf} s)
           [trap, win, (2, [4, 4, 4, 4], 1), (0, [], 3)])
      val () = check "the quiescent value is never below standing pat"
        (List.all
           (fn s =>
              #score (NQ.quiesce {maxPly = 4, alpha = ~inf - 1, beta = inf + 1}
                                 s)
              >= RandomGame.eval s) deepRoots)

      (* ---- games with known values ---- *)
      val () = section "tic-tac-toe"
      val empty = (0, 0)
      val tFull = TicA.S.searchFull 9 empty
      val tAB = TicA.S.search {depth = 9, alpha = ~inf, beta = inf} empty
      val tTable = TicA.T.newTable 8191
      val tTT = TicA.T.search tTable {depth = 9, alpha = ~inf, beta = inf} empty
      val () = checkInt "value of the empty board: a draw" (0, #score tFull)
      val () = checkInt "every game of tic-tac-toe" (549946, #nodes tFull)
      val () = check "alphaBeta and the table agree"
                 (#score tAB = 0 andalso #score tTT = 0)
      val () = check "nodes: negamax > alphaBeta > table"
                 (#nodes tFull > #nodes tAB andalso #nodes tAB > #nodes tTT)
      val () = check "pvs, idab, ordered search: a draw"
                 (#1 (TicA.S.pvs 9 (~inf) inf empty) = 0
                  andalso #1 (TicA.S.idab 9 empty) = 0
                  andalso #score (TicA.O.deepen 9 empty) = 0)
      val () = check "mateSearch: nothing decided"
                 (let val r = TicA.S.mateSearch 9 empty
                  in #score r = 0 andalso #plies r = NONE end)
      (* X in the centre, O on an edge: X wins *)
      val edge = TicTacToe.apply (TicTacToe.apply empty 4) 1
      val () = check "centre then edge loses"
                 (#1 (TicA.T.alphaBeta tTable 7 (~inf) inf edge) = inf
                  andalso #score (TicA.S.mateSearch 7 edge) = inf
                  andalso #plies (TicA.S.mateSearch 7 edge) = SOME 5)
      val early = TicA.reach 3 empty
      val () = checkInt "positions within three plies" (586, length early)
      val () = checkString "all searches, depth 4, every such position"
                 ("", TicA.report [4] early)
      val () = check "table and alphaBeta: full depth, within two plies"
        (List.all
           (fn s =>
              #1 (TicA.T.pvs tTable 9 (~inf) inf s)
              = #1 (TicA.S.alphaBeta 9 (~inf) inf s))
           (TicA.reach 2 empty))

      val () = section "Nim"
      fun nimSum hs =
        Word.toInt (List.foldl Word.xorb 0w0 (List.map Word.fromInt hs))
      val upTo3 = [0, 1, 2, 3]
      val triples =
        List.concat
          (List.map (fn a =>
             List.concat
               (List.map (fn b => List.map (fn c => [a, b, c]) upTo3) upTo3))
             upTo3)
      (* Bouton 1901: the side to move wins exactly when the xor of the heap
         sizes is not 0 *)
      fun won hs = nimSum hs <> 0
      val () = check "alphaBeta: won exactly when the nim-sum is not 0"
        (List.all
           (fn hs =>
              #1 (NimA.S.alphaBeta 10 (~inf) inf hs)
              = (if won hs then inf else ~inf)) triples)
      val shared = NimA.T.newTable 1021
      val () = check "table: the same, one table for all 64 positions"
        (List.all
           (fn hs =>
              #1 (NimA.T.pvs shared 10 (~inf) inf hs)
              = (if won hs then inf else ~inf)) triples)
      val () = check "the move found leaves nim-sum 0"
        (List.all
           (fn hs =>
              not (won hs)
              orelse (case #best (NimA.T.search shared
                                    {depth = 10, alpha = ~inf, beta = inf} hs) of
                        SOME m => nimSum (Nim.apply hs m) = 0
                      | NONE => false)) triples)
      val () = check "3-4-5 is won, 1-4-5 is lost"
                 (#score nimTT = inf
                  andalso #1 (NimA.T.alphaBeta nimTable 10 (~inf) inf [1, 4, 5])
                          = ~inf)
      val () = checkString "all searches, depth 4, within two plies of 2-3-2"
                 ("", NimA.report [4] (NimA.reach 2 [2, 3, 2]))
      (* one heap: take it all *)
      val () = check "mateSearch: a single heap is won in one ply"
                 (let val r = NimA.S.mateSearch 5 [0, 4, 0]
                  in #plies r = SOME 1 andalso #move r = SOME (1, 4) end)

      val () = section "connect-3 on 4x4"
      val start = (0, 0)
      val c3early = C3A.reach 3 start
      val () = checkInt "positions within three plies" (85, length c3early)
      val () = checkString "all searches, depths 1 and 5, every such position"
                 ("", C3A.report [1, 5] c3early)
      val c3 = C3A.S.mateSearch 9 start
      val c3table = C3A.T.newTable 4099
      val () = check "the first player wins, and every search says so"
                 (#score c3 = inf
                  andalso #1 (C3A.S.alphaBeta 9 (~inf) inf start) = inf
                  andalso #1 (C3A.T.pvs c3table 9 (~inf) inf start) = inf
                  andalso #score (C3A.O.deepen 9 start) = inf)
      (* the distance agrees with the shallowest depth at which plain
         alpha-beta sees the win *)
      val () = check "the win is as far away as mateSearch says"
                 (case #plies c3 of
                    SOME n =>
                      #1 (C3A.S.alphaBeta n (~inf) inf start) = inf
                      andalso #1 (C3A.S.alphaBeta (n - 1) (~inf) inf start)
                              < inf
                  | NONE => false)
      val () = checkInt "plies to the win" (9, valOf (#plies c3))
      val () = check "table: fewer nodes than plain alpha-beta at depth 9"
                 (#nodes (C3A.T.search (C3A.T.newTable 4099)
                            {depth = 9, alpha = ~inf, beta = inf}
                            (Connect3.apply start 0))
                  < #nodes (C3A.S.search {depth = 9, alpha = ~inf, beta = inf}
                              (Connect3.apply start 0)))
    in
      ()
    end
end

(* ====================================================================== *)
(* Checks added after the review of the second feature round.              *)

(* The largest int, read through a ref so that no compiler folds it into the
   calls below; 2^31 - 1 where `int` has no limit. *)
val largestInt = ref (case Int.maxInt of
                        SOME m => m
                      | NONE => 1073741823 * 2 + 1)

(* ---- one ply: move 1 scores 5 for the mover, move 2 scores 7; the static
   order tries move 2 first ---- *)
structure TwoLeaves =
struct
  type state = int
  type move  = int
  fun hash (s : state) = s
  fun moves s = if s = 0 then [1, 2] else []
  fun apply (_ : state) (m : move) = m
  fun terminal s = s <> 0
  fun eval 1 = ~5
    | eval 2 = ~7
    | eval _ = 0
  fun sameMove (a : move, b) = a = b
  fun order (_ : state) (ms : move list) = List.rev ms
  fun moveIndex (m : move) = m
end

(* ---- RandomGame with a static order that depends on the state ---- *)
structure RandomRotated =
struct
  open RandomEq
  fun order ((_, s) : state) (ms : move list) =
    let val k = if null ms then 0 else s mod 7 mod length ms
    in List.drop (ms, k) @ List.take (ms, k) end
end

(* ---- RandomGame with leaves at the ends of `int` ---- *)
structure RandomExtreme : GAME =
struct
  open RandomGame
  fun eval (_, s) =
    let val m = !largestInt
    in
      case s div 11 mod 6 of
        0 => m
      | 1 => ~m
      | 2 => m - 1
      | 3 => 1 - m
      | 4 => 0
      | _ => 7
    end
end

(* ---- 200 moves at every node; 37 history keys, so most counts are shared
   and the order of equal counts matters ---- *)
structure WideOrd =
struct
  type state = int * int
  type move  = int
  fun hash ((_, s) : state) = s
  fun moves (_ : state) = List.tabulate (200, fn i => i)
  fun apply (d, s) m = (d - 1, (s * 131 + m * 4001 + 17) mod 10007)
  fun terminal (d, _) = d = 0
  fun eval (_, s) = s * 7919 mod 2001 - 1000
  fun sameMove (a : move, b) = a = b
  fun order (_ : state) (ms : move list) = ms
  fun moveIndex (m : move) = m mod 37
end

(* ---- tic-tac-toe hashed over 64 large numbers: summing them up with
   `h * 3 + v` would leave a 32-bit int after about twenty steps ---- *)
structure TicWideHash : HASHED_GAME =
struct
  open TicTacToe
  fun cells (a, b) = List.tabulate (64, fn i => (a + i) * 1000003 - b)
  fun hash s = GameHash.ints (cells s)
end

(* ---- tic-tac-toe with hashes at the ends of `int` ---- *)
structure TicEndHash : HASHED_GAME =
struct
  open TicTacToe
  fun hash (a, b) =
    let val m = !largestInt
    in
      case (a + b) mod 4 of
        0 => ~m - 1
      | 1 => m
      | 2 => ~m
      | _ => ~1
    end
end

(* ---- a hash that fails the way fixed-width arithmetic does ---- *)
structure TicBadHash : HASHED_GAME =
struct
  open TicTacToe
  fun hash ((a, _) : state) : int = if a >= 0 then raise Overflow else 0
end

(* ---- a chain of 60000 plies; at each node move 0 leaves it for a leaf ---- *)
structure DeepCut =
struct
  type state = int * int   (* plies of chain left, value of a leaf *)
  type move  = int
  fun hash ((n, _) : state) = n
  fun moves (_ : state) = [0, 1]
  fun apply (n, _) 0 = (0, n mod 7 - 3)
    | apply (n, _) _ = (n - 1, 0)
  fun terminal (n, _) = n = 0
  fun eval ((_, v) : state) = v
  fun sameMove (a : move, b) = a = b
  fun order (_ : state) (ms : move list) = ms
  fun moveIndex (m : move) = m
end

structure DeepCutS = GameTreeSearch (DeepCut)
structure DeepCutO = GameTreeSearchOrdered (DeepCut)
structure TwoS = GameTreeSearch (TwoLeaves)
structure TwoO = GameTreeSearchOrdered (TwoLeaves)
structure RotO = GameTreeSearchOrdered (RandomRotated)
structure ExtS = GameTreeSearch (RandomExtreme)
structure WideO = GameTreeSearchOrdered (WideOrd)
structure WideOrdS = GameTreeSearch (WideOrd)
structure TicWideT = GameTreeSearchTT (TicWideHash)
structure TicEndT = GameTreeSearchTT (TicEndHash)
structure TicBadT = GameTreeSearchTT (TicBadHash)
structure TicBadS = GameTreeSearch (TicBadHash)

structure ReviewTests =
struct
  open Harness

  val inf = 1000000

  fun run () =
    let
      (* ---- ordered search in narrow windows (review S1) ---- *)
      val () = section "move ordering: narrow windows"
      val twoWindow = {depth = 1, alpha = 0, beta = 4}
      val () = checkInt "two leaves: the value is 7" (7, #1 (TwoS.negamax 1 0))
      val () = checkInt "two leaves: alphaBeta stops at the first move"
                 (5, #1 (TwoS.alphaBeta 1 0 4 0))
      val () = checkInt "two leaves: the ordered search stops at the other"
                 (7, #score (TwoO.search twoWindow 0))
      val () = check "two leaves: both are lower bounds, at least beta"
                 (#1 (TwoS.alphaBeta 1 0 4 0) >= 4
                  andalso #score (TwoO.search twoWindow 0) >= 4
                  andalso #score (TwoO.search twoWindow 0)
                          <= #1 (TwoS.negamax 1 0))
      val () = checkInt "two leaves: the same score once the window holds it"
                 (#1 (TwoS.alphaBeta 1 0 8 0),
                  #score (TwoO.search {depth = 1, alpha = 0, beta = 8} 0))

      (* Every root of RandomGame to depth 5 with windows placed around its
         value. Returns (cases, failures, cases in which the ordered score
         is not alphaBeta's, those of them with the value inside the
         window). *)
      val roots =
        List.concat
          (List.tabulate
             (5, fn d => List.tabulate (150, fn i => (d + 1, i * 61 + 3))))
      fun windowsAt v =
        [(v - 1, v + 1), (v, v + 1), (v - 1, v), (v + 1, v + 2),
         (v - 2, v - 1), (v, v), (v - 50, v + 50), (v + 3, v + 900),
         (v - 900, v - 3), (0, 1), (~1, 0), (~3, 3), (inf - 1, inf),
         (~inf, 1 - inf), (999000, 999001)]
      fun tally search optimal pvOK =
        List.foldl
          (fn (s as (d, _), acc) =>
             let
               val v = #1 (RS.negamax d s)
             in
               List.foldl
                 (fn ((alpha, beta), (cases, bad, differ, differInside)) =>
                    let
                      val a = #1 (RS.alphaBeta d alpha beta s)
                      val r : RandomA.S.result =
                        search {depth = d, alpha = alpha, beta = beta} s
                      val w = #score r
                      val inside = alpha < v andalso v < beta
                      val ok =
                        if inside
                        then w = v andalso a = v
                             andalso optimal d s v (#best r)
                             andalso pvOK d s r
                        else if v <= alpha
                        then v <= w andalso w <= alpha
                             andalso v <= a andalso a <= alpha
                        else beta <= w andalso w <= v
                             andalso beta <= a andalso a <= v
                    in
                      (cases + 1, if ok then bad else bad + 1,
                       if w = a then differ else differ + 1,
                       if w <> a andalso inside then differInside + 1
                       else differInside)
                    end)
                 acc (windowsAt v)
             end)
          (0, 0, 0, 0) roots
      val (nO, badO, difO, inO) =
        tally RandomA.O.search RandomA.optimal RandomA.pvOK
      val (nR, badR, difR, inR) =
        tally RandomA.R.search RandomA.optimal RandomA.pvOK
      val (nX, badX, difX, inX) =
        tally RotO.search RandomA.optimal RandomA.pvOK
      val () = checkInt "cases per order" (11250, nO)
      val () = checkInt "given order: exact inside, a bound on the same side"
                 (0, badO)
      val () = checkInt "reversed order: the same" (0, badR)
      val () = checkInt "order depending on the state: the same" (0, badX)
      val () = checkInt "never another score than alphaBeta inside the window"
                 (0, inO + inR + inX)
      val () = check "outside the window the bound can be another one"
                 (difR > 0 andalso difX > 0)
      val () = check "reversed order: the cases that differ"
                 (nR = nO andalso nX = nO andalso difR < nR)

      (* Tic-tac-toe is a draw: value 0 at depth 9. *)
      val tttEmpty = (0, 0)
      fun ttt (alpha, beta) =
        (#score (TicA.O.search {depth = 9, alpha = alpha, beta = beta}
                               tttEmpty),
         #score (TicA.R.search {depth = 9, alpha = alpha, beta = beta}
                               tttEmpty))
      val () = check "tic-tac-toe in (-1, 1): exactly 0" (ttt (~1, 1) = (0, 0))
      val () = check "tic-tac-toe in (0, 1): an upper bound, 0"
                 (ttt (0, 1) = (0, 0))
      val () = check "tic-tac-toe in (-1, 0): a lower bound, 0"
                 (ttt (~1, 0) = (0, 0))
      val () = check "tic-tac-toe in (1, 2): at most 1 and at least 0"
                 (let val (a, b) = ttt (1, 2)
                  in 0 <= a andalso a <= 1 andalso 0 <= b andalso b <= 1 end)
      val () = check "tic-tac-toe in (-2, -1): at least -1 and at most 0"
                 (let val (a, b) = ttt (~2, ~1)
                  in ~1 <= a andalso a <= 0 andalso ~1 <= b andalso b <= 0 end)
      val tttNarrow =
        TicA.O.search {depth = 9, alpha = ~1, beta = 1} tttEmpty
      val () = check "tic-tac-toe in (-1, 1): a full line, no more nodes"
                 (length (#pv tttNarrow) = 9
                  andalso TicA.pvOK 9 tttEmpty tttNarrow
                  andalso #nodes tttNarrow
                          <= #nodes (TicA.O.search
                                      {depth = 9, alpha = ~inf, beta = inf}
                                      tttEmpty))

      (* ---- history sort (review N6) ---- *)
      val () = section "move ordering: history sort"
      (* Scores, node counts, cutoffs and lines recorded with the insertion
         sort that the merge sort replaced: a stable sort gives the same
         order, so the same tree. *)
      fun shape (r : WideO.result) =
        [#score r, #nodes r, #cutoffs r] @ #pv r
      val wideRoot = (3, 1)
      val () = checkIntList "200 moves a node: search"
                 ([987, 500376, 4478, 0, 32, 53],
                  shape (WideO.search {depth = 3, alpha = ~inf, beta = inf}
                                      wideRoot))
      val () = checkIntList "200 moves a node: deepen"
                 ([987, 547843, 4849, 11, 59, 102],
                  shape (WideO.deepen 3 wideRoot))
      val () = checkIntList "200 moves a node: narrow window"
                 ([103, 446, 201, 0, 173, 45],
                  shape (WideO.search {depth = 3, alpha = ~100, beta = 100}
                                      wideRoot))
      val () = checkIntList "200 moves a node: another root"
                 ([987, 514638, 4280, 16, 128, 57],
                  shape (WideO.deepen 3 (3, 2)))
      (* A cutoff 60000 plies above the depth limit: the square of that
         depth does not fit a 32-bit int, and the history count used to be
         raised by it. *)
      val deep = {depth = 60000, alpha = ~inf, beta = inf}
      val () = checkString "a cutoff at depth 60000 does not overflow"
                 ("0 0",
                  (Int.toString (#score (DeepCutO.search deep (60000, 0)))
                   ^ " "
                   ^ Int.toString (#score (DeepCutS.search deep (60000, 0))))
                  handle Overflow => "Overflow")
      val () = check "and the plain search does take a cutoff there"
                 (#cutoffs (DeepCutS.search deep (60000, 0)) >= 1)
      val () = checkInt "200 moves a node: the score of alphaBeta"
                 (#1 (WideOrdS.alphaBeta 3 (~inf) inf wideRoot),
                  #score (WideO.search {depth = 3, alpha = ~inf, beta = inf}
                                       wideRoot))

      (* ---- deepen with scores at the ends of int (review N1) ---- *)
      val () = section "deepen: scores of Int.maxInt"
      val top = !largestInt
      val extremeRoots =
        List.concat
          (List.tabulate
             (4, fn d => List.tabulate (120, fn i => (d + 1, i * 83 + 5))))
      fun bestIsBest (d, s) v NONE =
            RandomExtreme.terminal (d, s)
            orelse null (RandomExtreme.moves (d, s))
        | bestIsBest (d, s) v (SOME m) =
            ~ (#1 (ExtS.negamax (d - 1) (RandomExtreme.apply (d, s) m))) = v
      fun extremeOK window =
        List.all
          (fn s as (d, _) =>
             let
               val (v, _) = ExtS.idab d s
               val r = ExtS.deepen {maxDepth = d, maxNodes = NONE,
                                    window = window} s
             in
               #score r = v andalso v = #1 (ExtS.negamax d s)
               andalso bestIsBest s v (#best r)
             end)
          extremeRoots
      val () = check "no window: the score of idab and a best move"
                 (extremeOK NONE)
      val () = check "window 1: the same" (extremeOK (SOME 1))
      val () = check "window 5: the same" (extremeOK (SOME 5))
      val () = check "a window of Int.maxInt: the same" (extremeOK (SOME top))
      val () = check "some of these roots score Int.maxInt"
                 (List.exists (fn s as (d, _) => #1 (ExtS.idab d s) = top)
                              extremeRoots)

      (* ---- table sizes (review N4) ---- *)
      val () = section "transposition table: sizes"
      val () = checkInt "maxSlots" (16777216, TicWideT.maxSlots)
      fun sizeRaised n =
        (ignore (TicWideT.newTable n); "no exception")
        handle Size => "Size"
             | Overflow => "Overflow"
             | _ => "another exception"
      val () = checkString "newTable (maxSlots + 1) raises Size"
                 ("Size", sizeRaised (TicWideT.maxSlots + 1))
      val () = checkString "newTable Int.maxInt raises Size"
                 ("Size", sizeRaised top)
      val () = checkString "newTable (Int.maxInt - 1) raises Size"
                 ("Size", sizeRaised (top - 1))
      val () = checkInt "a table of 2^17 slots"
                 (131072, TicWideT.slots (TicWideT.newTable 131072))
      val () = checkInt "newTable of the smallest int has one slot"
                 (1, TicWideT.slots (TicWideT.newTable (~top - 1)))

      (* ---- hashes (review N5) ---- *)
      val () = section "GameHash"
      val limit = 1073741824
      fun inRange h = 0 <= h andalso h < limit
      val () = checkInt "bits" (30, GameHash.bits)
      val () = checkInt "ints [] = empty" (GameHash.empty, GameHash.ints [])
      val () = checkInt "ints [v] = combine (empty, v)"
                 (GameHash.combine (GameHash.empty, 42), GameHash.ints [42])
      val () = checkInt "ints is a left fold"
                 (GameHash.combine (GameHash.combine (GameHash.ints [1], 2), 3),
                  GameHash.ints [1, 2, 3])
      (* The same numbers under every compiler: these were printed once and
         are compared by both. *)
      val () = checkIntList "fixed values"
                 ([354230786, 545967921, 956737372, 1021287549, 908973455,
                   25267875],
                  [GameHash.combine (0, 0), GameHash.combine (0, 1),
                   GameHash.combine (1, 0), GameHash.ints [1, 2, 3],
                   GameHash.ints [3, 2, 1], GameHash.combine (~1, ~1)])
      val ends = [top, ~top, ~top - 1, top - 1, 0, 1, ~1, limit, limit - 1,
                  ~limit, 65536, ~65536]
      val () = check "any two ints: in range, no exception"
                 (List.all
                    (fn h => List.all (fn v => inRange (GameHash.combine (h, v)))
                                      ends)
                    ends)
      val () = checkIntList "the ends of a 32-bit int: fixed values"
                 ([976335059, 869444469, 663196023, 695406219],
                  [GameHash.combine (0, 2147483647),
                   GameHash.combine (0, ~2147483647 - 1),
                   GameHash.combine (2147483647, 2147483647),
                   GameHash.ints [~2147483647 - 1, 2147483647, ~1]])
      val () = check "the high bits of an int count"
                 (GameHash.combine (0, limit) <> GameHash.combine (0, 0)
                  andalso GameHash.combine (0, limit * ~1)
                          <> GameHash.combine (0, 0)
                  andalso GameHash.combine (0, ~1) <> GameHash.combine (0, 0))
      (* 64 cells of 0, 1 or 2, the shape of a board: the plain sum
         h * 3 + v does not fit 32 bits. *)
      fun step x = (x * 1103 + 12345) mod 65521
      fun board seed =
        let
          fun cells (0, _, acc) = acc
            | cells (n, x, acc) = cells (n - 1, step x, x mod 3 :: acc)
        in
          cells (64, step (seed + 1), [])
        end
      val boards = List.tabulate (2000, fn i => GameHash.ints (board i))
      fun distinct xs =
        let
          val seen = Array.array (4096, false)
          val () = List.app (fn h => Array.update (seen, h mod 4096, true)) xs
        in
          Array.foldl (fn (b, k) => if b then k + 1 else k) 0 seen
        end
      val () = check "2000 boards of 64 cells: in range"
                 (List.all inRange boards)
      (* 2000 balls in 4096 boxes fill about 1580 of them when spread
         evenly. *)
      val () = check "2000 boards: spread over a table of 4096 slots"
                 (distinct boards > 1400)
      val () = check "neighbouring ints: spread over a table of 4096 slots"
                 (distinct (List.tabulate (2000, fn i => GameHash.ints [i]))
                  > 1400)

      val () = section "transposition table: hashes"
      val wideTable = TicWideT.newTable 8191
      val wide = TicWideT.search wideTable
                   {depth = 9, alpha = ~inf, beta = inf} tttEmpty
      val () = checkInt "GameHash over 64 large cells: tic-tac-toe is a draw"
                 (0, #score wide)
      val () = checkIntList "the same tree under every compiler"
                 ([4316, 1942], [#nodes wide, TicWideT.entries wideTable])
      val () = check "fewer nodes than without a table"
                 (#nodes wide
                  < #nodes (TicA.S.search {depth = 9, alpha = ~inf, beta = inf}
                                          tttEmpty))
      val endTable = TicEndT.newTable 64
      val () = check "hashes of Int.minInt, Int.maxInt and -1"
                 (#1 (TicEndT.alphaBeta endTable 9 (~inf) inf tttEmpty) = 0
                  andalso #1 (TicEndT.pvs endTable 9 (~inf) inf tttEmpty) = 0
                  andalso #1 (TicEndT.idab endTable 6 tttEmpty) = 0
                  andalso TicEndT.entries endTable > 0)
      fun raised f =
        (ignore (f ()); "no exception")
        handle Overflow => "Overflow"
             | _ => "another exception"
      val badTable = TicBadT.newTable 64
      val () = checkString "a hash that raises Overflow: alphaBeta raises it"
                 ("Overflow",
                  raised (fn () => TicBadT.alphaBeta badTable 2 (~inf) inf
                                                     tttEmpty))
      val () = checkString "a hash that raises Overflow: so does deepen"
                 ("Overflow", raised (fn () => TicBadT.deepen badTable 2 tttEmpty))
      val () = checkInt "and the table is left empty"
                 (0, TicBadT.entries badTable)
      val () = checkString "the plain search never calls hash"
                 ("no exception",
                  raised (fn () => TicBadS.alphaBeta 9 (~inf) inf tttEmpty))
    in
      ()
    end
end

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

      (* ---- everything added since ---- *)
      val () = MoreTests.run ()

      (* ---- added after the review of those ---- *)
      val () = ReviewTests.run ()
    in
      Harness.run ()
    end

  val run = runAll
end
