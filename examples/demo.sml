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
     A fixed tree of depth 3 with hand-computed minimax = 5.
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
