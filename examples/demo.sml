(* examples/demo.sml — sml-mancala *)
val () =
  let
    val s4 = Mancala.startPos 4
    val () = print "=== Kalah Mancala (4 stones/pit) ===\n"
    val () = print (Mancala.toString s4)
    val () = print ("Legal moves: " ^
      String.concatWith "," (List.map Int.toString (Mancala.legalMoves s4)) ^ "\n")
    (* Play pit 2: gets extra turn *)
    val s1 = Mancala.makeMove s4 2
    val () = print ("\nAfter S plays pit 2 (lands in store -> extra turn):\n")
    val () = print (Mancala.toString s1)
    val () = print ("To move: " ^ (if Mancala.toMove s1 = Mancala.South then "South" else "North") ^ "\n")
    (* Best move *)
    val () = print ("\nBest move for South (depth 4): ")
    val () = case Mancala.bestMove 4 s4 of
               NONE => print "none\n"
             | SOME m => print ("pit " ^ Int.toString m ^ "\n")
  in () end
