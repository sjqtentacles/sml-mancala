(* test.sml — tests for sml-mancala *)
structure Tests =
struct
  open Harness

  fun runAll () =
    let
      val s4 = Mancala.startPos 4   (* standard 4-stone start *)

      val () = section "start position"
      val () = checkInt "South to move" (Mancala.South, Mancala.toMove s4)
      val () = check "not terminal" (not (Mancala.terminal s4))
      val () = checkInt "6 legal moves" (6, List.length (Mancala.legalMoves s4))
      val () = checkInt "store S = 0" (0, Mancala.storeOf s4 Mancala.South)
      val () = checkInt "store N = 0" (0, Mancala.storeOf s4 Mancala.North)

      val () = section "sowing: South plays pit 2 (index 2)"
      (* s4: pits [4,4,4,4,4,4 | 0 | 4,4,4,4,4,4 | 0]
         South sows from pit 2: 4 stones go to pits 3,4,5,store(6)
         Result: [4,4,0,5,5,5,1 | 4,4,4,4,4,4,0] *)
      val s1 = Mancala.makeMove s4 2
      val () = checkInt "pit 2 = 0"    (0, Mancala.get s1 2)
      val () = checkInt "pit 3 = 5"    (5, Mancala.get s1 3)
      val () = checkInt "pit 4 = 5"    (5, Mancala.get s1 4)
      val () = checkInt "pit 5 = 5"    (5, Mancala.get s1 5)
      val () = checkInt "store = 1"    (1, Mancala.storeOf s1 Mancala.South)
      (* Extra turn: last stone in store -> South moves again *)
      val () = checkInt "extra turn: South" (Mancala.South, Mancala.toMove s1)

      val () = section "sowing: South plays pit 5 (lands in store, extra turn)"
      val s2 = Mancala.makeMove s4 5
      (* pits 5: 4 stones -> pit5 empties, +1 to store => pits[4,4,4,4,4,0,1] *)
      (* Wait: pit 5 has 4 stones, sow to 6(store),7,8,9 -> no store extra *)
      (* Let me reconsider: from pit 5, 4 stones: pos 6(store), 7, 8, 9 *)
      (* Last stone at 9, not in store -> North's turn *)
      val () = checkInt "turn after pit5" (Mancala.North, Mancala.toMove s2)

      val () = section "bestMove"
      val () = check "bestMove SOME" (isSome (Mancala.bestMove 4 s4))

      val () = section "toString"
      val () = check "toString non-empty" (String.size (Mancala.toString s4) > 0)

      val () = section "terminal sweep"
      (* Play to completion with always-first-move strategy *)
      fun playFirst s =
        if Mancala.terminal s then s
        else
          case Mancala.legalMoves s of
            [] => s
          | m :: _ => playFirst (Mancala.makeMove s m)
      val sf = playFirst s4
      val () = check "terminal" (Mancala.terminal sf)
      val (ss, ns) = Mancala.finalScore sf
      val () = checkInt "total stones = 48" (48, ss + ns)

      fun play s ms = List.foldl (fn (m, st) => Mancala.makeMove st m) s ms

      val () = section "bestMove: scores are relative to the player to move"
      fun best d s = case Mancala.bestMove d s of NONE => ~1 | SOME m => m
      val () = checkInt "South banks a stone at depth 1" (2, best 1 s4)
      val () = checkInt "North's best reply at depth 2" (9, best 2 (play s4 [0]))
      (* oracle: South maximises and North minimises the store difference *)
      fun minimax d s =
        if Mancala.terminal s
        then let val (a, b) = Mancala.finalScore s in (a - b, ~1) end
        else if d = 0
        then (Mancala.storeOf s Mancala.South - Mancala.storeOf s Mancala.North, ~1)
        else
          let
            fun better (a, b) =
              if Mancala.toMove s = Mancala.South then a > b else a < b
            fun value m = (#1 (minimax (d - 1) (Mancala.makeMove s m)), m)
            fun pick (x, y) = if better (#1 x, #1 y) then x else y
            val ms = Mancala.legalMoves s
          in List.foldl pick (value (hd ms)) (List.map value (tl ms)) end
      val positions = [[], [2], [0], [5], [0,7], [0,7,1,2], [0,7,1,2,7,3,7]]
      val () = List.app (fn d =>
        check ("agrees with plain minimax at depth " ^ Int.toString d)
          (List.all (fn ms => let val s = play s4 ms
                              in best d s = #2 (minimax d s) end) positions))
        [1, 2, 3, 4, 5]

      val () = section "bestMove counts the final sweep"
      val s1p = Mancala.startPos 1
      (* searched to the end: 2 would lose by 6, 3 loses by only 4 *)
      val () = checkInt "South, late game" (3, best 30 (play s1p [0,7,4,12,11,5,10]))
      (* 11 would leave South 8 ahead, 12 leaves it 6 ahead *)
      val () = checkInt "North, late game" (12, best 30 (play s1p [0,7,5,4,8,3,10,2]))

      val () = section "illegal moves"
      fun illegal s pit =
        (ignore (Mancala.makeMove s pit); false)
        handle Mancala.IllegalMove p => p = pit | _ => false
      val () = check "own store" (illegal s1 6)
      val () = check "opponent's pit" (illegal s4 7)
      val () = check "opponent's store" (illegal s4 13)
      val () = check "index 14" (illegal s4 14)
      val () = check "index -1" (illegal s4 ~1)

      val () = section "finished game"
      val over = play s4 [0,7,1,2,7,3,7,4,7,5]
      val () = check "terminal with stones left" (Mancala.terminal over)
      val () = checkIntList "no legal moves" ([], Mancala.legalMoves over)
      val () = check "makeMove refused" (illegal over 7)
      val () = check "bestMove NONE" (Mancala.bestMove 3 over = NONE)

      val () = section "startPos"
      val () = check "negative count raises Domain"
        ((ignore (Mancala.startPos ~1); false) handle Domain => true)
      val () = check "zero stones is already over"
        (Mancala.terminal (Mancala.startPos 0))

      val () = section "empty pit"
      val () = check "just-emptied pit" (illegal s1 2)
    in
      Harness.run ()
    end

  val run = runAll
end
