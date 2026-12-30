(* pikevm.sml — Russ Cox Pike VM over a Thompson NFA.

   Thread lists are kept in priority order, highest first: the first thread to
   reach a pc at a given position is the one Perl's backtracking would try
   first, so later arrivals at that pc are dropped. *)

structure PikeVm =
struct
  open Ast
  open Nfa

  type thread = {pc : int, caps : int Array.array}

  fun copyCaps caps =
      let
        val n = Array.length caps
        val a = Array.array (n, ~1)
        fun loop i =
            if i >= n then ()
            else (Array.update (a, i, Array.sub (caps, i)); loop (i + 1))
      in loop 0; a end

  fun isWordAt (s, i) =
      i >= 0 andalso i < String.size s andalso isWord (String.sub (s, i))

  fun bolOk (s, pos) = pos = 0 orelse String.sub (s, pos - 1) = #"\n"

  fun eolOk (s, pos) = pos = String.size s orelse String.sub (s, pos) = #"\n"

  fun wordBOk (s, pos) = isWordAt (s, pos - 1) <> isWordAt (s, pos)

  fun isMatchInstr instr =
      case instr of IMatch => true | _ => false

  fun threadPc ({pc, caps = _} : thread) = pc
  fun threadCaps ({pc = _, caps} : thread) = caps

  (* acc is in reverse priority order. *)
  fun addThread (instrs, s, pos, pc, caps, acc, seen) =
      if pc < 0 orelse pc >= Array.length instrs orelse Array.sub (seen, pc)
      then acc
      else
        let val _ = Array.update (seen, pc, true)
        in
          case Array.sub (instrs, pc) of
              ISplit (a, b) =>
                addThread (instrs, s, pos, b, caps,
                           addThread (instrs, s, pos, a, caps, acc, seen), seen)
            | IJump t => addThread (instrs, s, pos, t, caps, acc, seen)
            | ISave i =>
                let val caps' = copyCaps caps
                in Array.update (caps', i, pos);
                   addThread (instrs, s, pos, pc + 1, caps', acc, seen) end
            | IMatch => {pc = pc, caps = caps} :: acc
            | IBol =>
                if bolOk (s, pos)
                then addThread (instrs, s, pos, pc + 1, caps, acc, seen)
                else acc
            | IEol =>
                if eolOk (s, pos)
                then addThread (instrs, s, pos, pc + 1, caps, acc, seen)
                else acc
            | IBos =>
                if pos = 0
                then addThread (instrs, s, pos, pc + 1, caps, acc, seen)
                else acc
            | IEos =>
                if pos = String.size s
                then addThread (instrs, s, pos, pc + 1, caps, acc, seen)
                else acc
            | IWordB =>
                if wordBOk (s, pos)
                then addThread (instrs, s, pos, pc + 1, caps, acc, seen)
                else acc
            | INotWordB =>
                if not (wordBOk (s, pos))
                then addThread (instrs, s, pos, pc + 1, caps, acc, seen)
                else acc
            | _ => {pc = pc, caps = caps} :: acc
        end

  fun epsilon ({instrs, ...} : prog, s, pos, threads) =
      let
        val seen = Array.array (Array.length instrs, false)
        fun fold ([], acc) = List.rev acc
          | fold (t :: ts, acc) =
              fold (ts, addThread (instrs, s, pos, threadPc t, threadCaps t, acc, seen))
      in fold (threads, []) end

  fun runStep ({instrs, ...} : prog, s, pos, threads) =
      let
        val n = String.size s
        val c = if pos < n then SOME (String.sub (s, pos)) else NONE
        fun consume {pc, caps} =
            case Array.sub (instrs, pc) of
                IChar ch =>
                  (case c of
                       SOME c' => if c' = ch then SOME {pc=pc+1,caps=caps} else NONE
                     | NONE => NONE)
              | IAny =>
                  (case c of
                       SOME c' =>
                         if c' <> #"\n" then SOME {pc=pc+1,caps=caps}
                         else NONE
                     | NONE => NONE)
              | IClass pred =>
                  (case c of
                       SOME c' =>
                         if pred c' then SOME {pc=pc+1,caps=caps} else NONE
                     | NONE => NONE)
              | _ => NONE
      in List.mapPartial consume threads end

  fun capsToGroups (caps, ngroup) =
      Vector.tabulate (ngroup + 1, fn i =>
          let val st = Array.sub (caps, 2 * i)
              val en = Array.sub (caps, 2 * i + 1)
          in if st >= 0 andalso en >= 0 andalso en >= st then SOME (st, en - st) else NONE end)

  fun resultFromCaps ({ncap, ...} : prog, caps) =
      let
        val start = Array.sub (caps, 0)
        val endPos = Array.sub (caps, 1)
        val ngroup = ncap div 2 - 1
      in {start = start, len = endPos - start, groups = capsToGroups (caps, ngroup)} end

  (* Split a thread list at its first match: the threads before it stay alive,
     those behind it have lower priority and are dropped. In whole-string mode
     only a match at the end of the input counts. *)
  fun takeMatch ({instrs, ...} : prog, accept, clist) =
      let
        fun go ([], live) = (List.rev live, NONE)
          | go (t :: ts, live) =
              if not (isMatchInstr (Array.sub (instrs, threadPc t))) then go (ts, t :: live)
              else if accept then (List.rev live, SOME t)
              else go (ts, live)
      in go (clist, []) end

  fun runFrom (p as {start, ncap, ...} : prog, s, pos, whole) =
      let
        val n = String.size s
        val caps0 = Array.array (ncap, ~1)
        val clist0 = epsilon (p, s, pos, [{pc = start, caps = caps0}])
        fun loop (i, clist, best) =
            let
              val (live, found) = takeMatch (p, not whole orelse i = n, clist)
              val best' = case found of NONE => best | SOME _ => found
            in
              if i >= n orelse List.null live then best'
              else loop (i + 1, epsilon (p, s, i + 1, runStep (p, s, i, live)), best')
            end
      in
        case loop (pos, clist0, NONE) of
            SOME t => SOME (threadCaps t)
          | NONE => NONE
      end

  fun search (p, s, whole) =
      let
        val n = String.size s
        fun tryPos i =
            if whole andalso i > 0 then NONE
            else if i > n then NONE
            else
              case runFrom (p, s, i, whole) of
                  SOME caps =>
                    let val m = resultFromCaps (p, caps)
                        val st = #start m
                        val ln = #len m
                    in if whole andalso (st <> 0 orelse st + ln <> n) then NONE else SOME m end
                  | NONE => if whole then NONE else tryPos (i + 1)
      in tryPos 0 end

  fun matches (p, s) = Option.isSome (search (p, s, true))
end
