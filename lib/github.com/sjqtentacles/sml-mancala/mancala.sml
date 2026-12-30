(* mancala.sml — Kalah rules Mancala *)
structure Mancala :> MANCALA =
struct
  val South = 0
  val North = 1
  val PITS  = 6

  (* Board: 14 cells. Indices 0..5 = South pits, 6 = South store,
     7..12 = North pits, 13 = North store. *)
  val S_STORE = 6
  val N_STORE = 13
  val BOARD_SIZE = 14

  exception IllegalMove of int

  type state =
    { board  : int array
    , turn   : int    (* South=0 or North=1 *)
    }

  fun startPos n =
    if n < 0 then raise Domain else
    let val b = Array.array (BOARD_SIZE, 0)
        val () = List.app (fn i => Array.update (b, i, n))
                          (List.filter (fn i => i <> S_STORE andalso i <> N_STORE)
                                       (List.tabulate (BOARD_SIZE, fn i => i)))
    in  { board = b, turn = South } end

  fun get (st : state) i = Array.sub (#board st, i)
  fun storeOf (st : state) p = if p = South then get st S_STORE else get st N_STORE
  fun toMove (st : state) = #turn st

  fun terminal (st : state) =
    let
      fun allEmpty lo hi =
        List.all (fn i => Array.sub (#board st, i) = 0)
                 (List.tabulate (hi - lo + 1, fn i => i + lo))
    in
      allEmpty 0 5 orelse allEmpty 7 12
    end

  fun legalMoves (st : state) =
    if terminal st then []
    else
      let val p = #turn st
          val (lo, hi) = if p = South then (0, 5) else (7, 12)
      in  List.filter (fn i => Array.sub (#board st, i) > 0)
                      (List.tabulate (hi - lo + 1, fn i => i + lo))
      end

  fun finalScore (st : state) =
    let
      val b = Array.tabulate (BOARD_SIZE, fn i => Array.sub (#board st, i))
      (* Sweep remaining pits to stores *)
      val () = List.app (fn i =>
        let val v = Array.sub (b, i)
        in  Array.update (b, i, 0) ;
            Array.update (b, S_STORE, Array.sub (b, S_STORE) + v)
        end) (List.filter (fn i => i <> S_STORE andalso i <> N_STORE andalso i < 7)
                          (List.tabulate (BOARD_SIZE, fn i => i)))
      val () = List.app (fn i =>
        let val v = Array.sub (b, i)
        in  Array.update (b, i, 0) ;
            Array.update (b, N_STORE, Array.sub (b, N_STORE) + v)
        end) (List.filter (fn i => i <> S_STORE andalso i <> N_STORE andalso i > 6)
                          (List.tabulate (BOARD_SIZE, fn i => i)))
    in  (Array.sub (b, S_STORE), Array.sub (b, N_STORE)) end

  fun winner (st : state) =
    let val (s, n) = finalScore st
    in  if s > n then SOME South else if n > s then SOME North else NONE end

  (* Next pit in sowing order for player p, skipping opponent's store *)
  fun nextPit p pit =
    let val next = (pit + 1) mod BOARD_SIZE
    in  if (p = South andalso next = N_STORE) orelse
           (p = North andalso next = S_STORE)
        then (next + 1) mod BOARD_SIZE
        else next
    end

  (* Opposite pit for capture *)
  fun oppositePit pit = 12 - pit   (* pit i (0..5) <-> pit (12-i) (12..7) *)

  fun makeMove (st : state) pit =
    let
      val () = if List.exists (fn i => i = pit) (legalMoves st) then ()
               else raise IllegalMove pit
      val p = #turn st
      val b = Array.tabulate (BOARD_SIZE, fn i => Array.sub (#board st, i))
      val stones = Array.sub (b, pit)
      val () = Array.update (b, pit, 0)
      (* Sow *)
      fun sow 0 _ = ()
        | sow n pos =
            let val next = nextPit p pos
                val () = Array.update (b, next, Array.sub (b, next) + 1)
            in  sow (n - 1) next end
      val () = sow stones pit
      (* Find last stone position *)
      fun lastPos 1 pos = nextPit p pos
        | lastPos n pos = lastPos (n - 1) (nextPit p pos)
      val last = lastPos stones pit
      (* Extra turn? *)
      val extraTurn = (p = South andalso last = S_STORE) orelse
                      (p = North andalso last = N_STORE)
      (* Capture? *)
      val capture =
        not extraTurn andalso
        ((p = South andalso last >= 0 andalso last <= 5) orelse
         (p = North andalso last >= 7 andalso last <= 12)) andalso
        Array.sub (b, last) = 1  (* was empty, now has 1 *)
      val () =
        if capture then
          let val opp = oppositePit last
              val captured = Array.sub (b, last) + Array.sub (b, opp)
              val store = if p = South then S_STORE else N_STORE
              val () = Array.update (b, last, 0)
              val () = Array.update (b, opp, 0)
              val () = Array.update (b, store, Array.sub (b, store) + captured)
          in () end
        else ()
      val nextTurn = if extraTurn then p else (if p = South then North else South)
    in
      { board = b, turn = nextTurn }
    end

  fun toString (st : state) =
    let
      fun row lo hi = String.concatWith " "
                       (List.map (fn i => Int.toString (get st i))
                                 (List.tabulate (hi - lo + 1, fn i => i + lo)))
      val nRow = row 7 12
      val sRow = row 0 5
    in
      "N-store: " ^ Int.toString (storeOf st North) ^ "\n" ^
      "  N: " ^ String.concatWith " " (List.rev (String.tokens (fn c => c = #" ") nRow)) ^ "\n" ^
      "  S: " ^ sRow ^ "\n" ^
      "S-store: " ^ Int.toString (storeOf st South) ^ "\n"
    end

  (* Alpha-beta search. Scores are store differences from the point of view of
     the player to move. An extra turn leaves the same player to move, so the
     score and the window are negated only when the turn really passes (the
     generic engine in sml-gametree negates at every ply). *)
  local
    (* a finished game counts with its final sweep *)
    fun eval (st : state) =
      let val (s, n) = if terminal st then finalScore st
                       else (get st S_STORE, get st N_STORE)
      in  if toMove st = South then s - n else n - s end

    fun search depth alpha beta st =
      if depth <= 0 orelse terminal st then (eval st, NONE)
      else
        let
          fun score a m =
            let val st' = makeMove st m
            in  if toMove st' = toMove st
                then #1 (search (depth - 1) a beta st')
                else ~ (#1 (search (depth - 1) (~beta) (~a) st'))
            end
          fun loop [] _ best = best
            | loop (m :: ms) a (best, bm) =
                let val s = score a m
                    val best' = if s > best orelse not (isSome bm)
                                then (s, SOME m) else (best, bm)
                in  if s >= beta then best'
                    else loop ms (Int.max (a, s)) best'
                end
        in
          loop (legalMoves st) alpha (alpha, NONE)
        end
  in
    fun bestMove depth (st : state) =
      if terminal st then NONE
      else
        (* no store difference can reach the total number of stones plus one *)
        let val inf = Array.foldl (op +) 1 (#board st)
        in  #2 (search (Int.max (1, depth)) (~inf) inf st) end
  end

end
