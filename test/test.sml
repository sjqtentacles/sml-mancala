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
    in
      Harness.run ()
    end

  val run = runAll
end
