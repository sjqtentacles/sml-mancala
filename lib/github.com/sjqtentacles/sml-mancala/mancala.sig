(* mancala.sig — Kalah (Mancala) rules

   Board layout (6-pit Kalah, the most common variant):
   Player South (S) owns pits 0..5 and store 6.
   Player North (N) owns pits 7..12 and store 13.

   Sowing proceeds counter-clockwise from pit p:
     S's pits: 0→1→2→3→4→5→store(6)→7→8→...→12
     (N's store is skipped when S sows past pit 12)
   N sows: 7→8→9→10→11→12→store(13)→0→1→...→5
     (S's store is skipped when N sows)

   Special rules:
   - Extra turn: if the last stone lands in your own store, you go again.
   - Capture: if last stone lands in an empty pit on your own side, capture
     that stone and the stones in the opposite pit into your store.
   - End: when one player's pits are all empty, the other player's remaining
     stones all go to that player's store. Higher store wins.
*)

signature MANCALA =
sig
  val South : int   (* = 0 *)
  val North : int   (* = 1 *)
  val PITS  : int   (* = 6 *)

  type state

  (* Raised by makeMove on a pit that is not in legalMoves; carries the pit. *)
  exception IllegalMove of int

  (* startPos n: n stones per pit; raises Domain if n < 0 *)
  val startPos  : int -> state
  val get       : state -> int -> int  (* board index 0..13 *)
  val storeOf   : state -> int -> int  (* store of S=6, N=13 *)
  val toMove    : state -> int

  (* pit indices on current player's side; [] once the game is over *)
  val legalMoves  : state -> int list
  val makeMove    : state -> int -> state
  val terminal    : state -> bool
  val finalScore  : state -> int * int  (* (South store, North store) after sweep *)
  val winner      : state -> int option (* SOME South/North or NONE *)

  (* bestMove d: the current player's best move by a d-ply search on store
     difference, after the final sweep where the game ends within the search
     (the lowest pit on a tie); NONE once the game is over *)
  val bestMove    : int -> state -> int option
  val toString    : state -> string
end
