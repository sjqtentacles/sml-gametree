(* examples/demo.sml — deterministic demonstration of sml-gametree.

   We implement two tiny games and run the searchers on them.

   Game 1: The "Coin" game.
     Players alternate taking 1 or 2 coins from a pile.  The player who
     takes the last coin wins.  This is a classic Nim variant with known
     perfect play.
       - State = coins remaining (integer).
       - Terminal: coins = 0 (previous player won; current player lost).
       - Eval at terminal = ~INF (current player just lost).
       - Non-terminal heuristic: coins mod 3 = 0 means current player
         is in a losing position (value negative), otherwise positive.

   Game 2: The "Binary choice" game.
     A fixed tree of depth 3 whose value for the side to move at the root
     is -3 (by move 1).

   Game 3: Tic-tac-toe, to show the instrumented searches, the transposition
     table, move ordering and the node budget.

   Game 4: An exchange of captures, to show quiescence search.

   Game 5: A tree in which one player moves twice in a row.
*)

(* ------------------------------------------------------------------ *)
(* Game 1: Coin game (take 1 or 2 coins, last to take wins) *)
structure CoinGame : GAME =
struct
  type state = int   (* coins remaining *)
  type move  = int   (* 1 or 2 *)
  fun hash n = n
  fun moves 0 = []
    | moves 1 = [1]
    | moves _ = [1, 2]
  fun apply n m = n - m
  fun terminal n = (n = 0)
  (* Current player just moved into n coins; if n=0 the previous player
     took the last coin and won, so we lost: score ~INF.
     Otherwise use nimber parity: positions divisible by 3 are losing. *)
  fun eval 0 = ~1000000
    | eval n = if n mod 3 = 0 then ~50 else 50
end

structure CS = GameTreeSearch(CoinGame)

(* ------------------------------------------------------------------ *)
(* Game 2: fixed 3-level binary tree                                    *)
(* leaf values (left to right at depth 3): 5 8 1 9 3 7 2 6             *)
structure TreeGame : GAME =
struct
  type state = int * int   (* depth_remaining, index *)
  type move  = int         (* 0=left, 1=right *)
  val leaves = Array.fromList [5, 8, 1, 9, 3, 7, 2, 6]
  fun hash (d,i) = d * 100 + i
  fun moves (0,_) = []
    | moves _     = [0, 1]
  fun apply (d,i) m = (d-1, i*2+m)
  fun terminal (d,_) = (d = 0)
  fun eval (0,i) = Array.sub (leaves, i)
    | eval _     = 0
end

structure TS = GameTreeSearch(TreeGame)

val () =
  let
    (* Game 1: Coin game from 6 coins *)
    val () = print "=== Coin game (take 1 or 2; last to take wins) ===\n"
    fun fmtInt n = if n < 0 then "-" ^ Int.toString (~n) else Int.toString n
    fun showCoin n =
      let val (score, mv) = CS.negamax 10 n
          val mv_s = case mv of NONE => "none" | SOME m => Int.toString m
      in
        print ("  n=" ^ Int.toString n ^
               "  negamax=" ^ fmtInt score ^
               "  best=" ^ mv_s ^ "\n")
      end
    val () = List.app showCoin [1, 2, 3, 4, 5, 6, 7, 8, 9]

    (* Game 2: fixed tree *)
    val () = print "\n=== Binary tree game (depth 3) ===\n"
    val root = (3, 0)
    val (nmScore, nmMv) = TS.negamax 3 root
    val (abScore, abMv) = TS.alphaBeta 3 (~TS.INF) TS.INF root
    val (pvScore, pvMv) = TS.pvs 3 (~TS.INF) TS.INF root
    val (idScore, idMv) = TS.idab 3 root
    fun movStr (NONE) = "none"
      | movStr (SOME m) = Int.toString m
    val () = print ("  negamax   score=" ^ fmtInt nmScore ^
                    " move=" ^ movStr nmMv ^ "\n")
    val () = print ("  alphaBeta score=" ^ fmtInt abScore ^
                    " move=" ^ movStr abMv ^ "\n")
    val () = print ("  pvs       score=" ^ fmtInt pvScore ^
                    " move=" ^ movStr pvMv ^ "\n")
    val () = print ("  idab      score=" ^ fmtInt idScore ^
                    " move=" ^ movStr idMv ^ "\n")
    val () = print ("  bestMove        move=" ^ movStr (TS.bestMove 3 root) ^ "\n")
  in () end

(* ------------------------------------------------------------------ *)
(* Game 3: tic-tac-toe.  A state is (cells of the side to move, cells of
   the other side) as bit masks; a move is a cell 0..8.                 *)
structure Tic =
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
  (* only the player who has just moved can have a line *)
  fun eval (_, b) = if won b then ~1000000 else 0
  fun hash (a, b) = a * 512 + b
  (* HASHED_GAME *)
  fun same (x : state, y) = x = y
  (* ORDERED_GAME: centre first, then corners, then edges *)
  fun sameMove (x : move, y) = x = y
  fun moveIndex (m : move) = m
  fun order (_ : state) ms =
    List.filter (fn m => m = 4) ms
    @ List.filter (fn m => m <> 4 andalso m mod 2 = 0) ms
    @ List.filter (fn m => m mod 2 = 1) ms
end

structure XS = GameTreeSearch(Tic)
structure XT = GameTreeSearchTT(Tic)
structure XO = GameTreeSearchOrdered(Tic)

(* ------------------------------------------------------------------ *)
(* Game 4: an exchange on one square.  `chain` lists what each capture in
   turn wins; a state is (balance for the side to move, chain, waiting
   moves left).                                                         *)
datatype exchangeMove = Capture | Wait
structure Exchange =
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

structure ES = GameTreeSearch(Exchange)
structure EQ = GameTreeSearchQuiet(Exchange)

(* ------------------------------------------------------------------ *)
(* Game 5: each node names its mover; a leaf is worth its number to
   player 0.                                                            *)
datatype turnTree = TLeaf of int * int | TNode of int * turnTree list
structure TurnTree =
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

structure PS = GameTreeSearch(TurnTree)
structure PT = GameTreeSearchTurns(TurnTree)

val () =
  let
    fun fmtInt n = if n < 0 then "-" ^ Int.toString (~n) else Int.toString n
    fun line ms = String.concatWith " " (List.map Int.toString ms)
    fun best NONE = "none"
      | best (SOME m) = Int.toString m

    val () = print "\n=== Tic-tac-toe from the empty board (depth 9) ===\n"
    val empty = (0, 0)
    val inf = XS.INF
    val window = {depth = 9, alpha = ~inf, beta = inf}
    val full = XS.searchFull 9 empty
    val ab = XS.search window empty
    val table = XT.newTable 8191
    val tt = XT.search table window empty
    val warm = XT.search table window empty
    val ordered = XO.search window empty
    fun show name (r : XS.result) =
      print ("  " ^ name ^ " score=" ^ fmtInt (#score r)
             ^ " nodes=" ^ Int.toString (#nodes r)
             ^ " cutoffs=" ^ Int.toString (#cutoffs r) ^ "\n")
    val () = show "negamax (searchFull)  " full
    val () = show "alpha-beta (search)   " ab
    val () = show "ordered alpha-beta    " ordered
    val () = show "transposition table   " tt
    val () = show "same table, again     " warm
    val () = print ("  principal variation: " ^ line (#pv ab) ^ "\n")
    val () = print ("  table: " ^ Int.toString (XT.entries table) ^ " entries in "
                    ^ Int.toString (XT.slots table) ^ " slots\n")

    val () = print "\n=== Iterative deepening under a node budget ===\n"
    fun budget k =
      let val r = XS.idabBudget {maxDepth = 9, maxNodes = k} empty
      in
        print ("  maxNodes=" ^ Int.toString k
               ^ "  completed depth=" ^ Int.toString (#depth r)
               ^ " nodes=" ^ Int.toString (#nodes r)
               ^ " best=" ^ best (#best r) ^ "\n")
      end
    val () = List.app budget [5, 100, 1000, 10000, 100000]
    val asp = XS.deepen {maxDepth = 9, maxNodes = NONE, window = SOME 1} empty
    val () = print ("  no budget, aspiration window 1: depth="
                    ^ Int.toString (#depth asp) ^ " score=" ^ fmtInt (#score asp)
                    ^ " nodes=" ^ Int.toString (#nodes asp) ^ "\n")

    val () = print "\n=== Quiescence: take 1, lose 9 to the recapture ===\n"
    val trap = (0, [1, 9], 2)
    fun mv NONE = "none"
      | mv (SOME Capture) = "capture"
      | mv (SOME Wait) = "wait"
    val (ps, pm) = ES.negamax 1 trap
    val q = EQ.search {depth = 1, maxPly = 8, alpha = ~inf, beta = inf} trap
    val () = print ("  plain depth 1      score=" ^ fmtInt ps
                    ^ " move=" ^ mv pm ^ "\n")
    val () = print ("  quiescent depth 1  score=" ^ fmtInt (#score q)
                    ^ " move=" ^ mv (#best q) ^ "\n")

    val () = print "\n=== Extra turn: move 0 lets player 0 move again ===\n"
    val tree = TNode (0, [TNode (0, [TLeaf (1, 3), TLeaf (1, 1)]),
                          TNode (1, [TLeaf (0, 5), TLeaf (0, 2)])])
    val (gs, gm) = PS.negamax 2 tree
    val (ts, tm) = PT.negamax 2 tree
    val () = print ("  GameTreeSearch       score=" ^ fmtInt gs
                    ^ " move=" ^ best gm ^ "   (negates every ply: wrong here)\n")
    val () = print ("  GameTreeSearchTurns  score=" ^ fmtInt ts
                    ^ " move=" ^ best tm ^ "\n")

    (* A board of 64 cells, each 0, 1 or 2. The obvious hash, h * 3 + cell,
       passes 2^31 after 20 cells and raises Overflow where int has 32 bits;
       GameHash.ints takes any ints and gives the same value everywhere. *)
    val () = print "\n=== A hash for a table: 64 cells, no overflow ===\n"
    val board = List.tabulate (64, fn i => (i * i + i div 3) mod 3)
    val h = GameHash.ints board
    val () = print ("  GameHash.ints board = " ^ Int.toString h
                    ^ "  (slot " ^ Int.toString (h mod 8191) ^ " of 8191)\n")
    val () = print ("  with the side to move: "
                    ^ Int.toString (GameHash.combine (h, 1)) ^ "\n")
    val () = print ("  newTable (maxSlots + 1): "
                    ^ ((ignore (XT.newTable (XT.maxSlots + 1)); "a table")
                       handle Size => "Size") ^ "\n")
  in () end
