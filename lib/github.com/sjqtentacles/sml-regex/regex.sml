(* regex.sml — public REGEX facade over parse, NFA compile, and Pike VM. *)

structure Regex :> REGEX =
struct
  open Nfa

  type re = prog
  type matchResult = {start : int, len : int, groups : (int * int) option vector}

  exception Syntax = Ast.Syntax

  fun compile s = Nfa.compile (Parse.parse s)

  fun matches r s = PikeVm.matches (r, s)
  fun matchStr pat s = matches (compile pat) s

  fun find r s = PikeVm.search (r, s, false)

  fun findAll r s =
      let
        val n = String.size s
        fun scan (i, acc) =
            if i > n then List.rev acc
            else
              case PikeVm.runFrom (r, s, i, false) of
                  SOME caps =>
                    let
                      val m = PikeVm.resultFromCaps (r, caps)
                      val next = if #len m = 0 then i + 1 else i + #len m
                    in scan (next, m :: acc) end
                | NONE => scan (i + 1, acc)
      in scan (0, []) end

  fun nGroups ({ncap, ...} : re) = ncap div 2 - 1

  fun groupName ({names, ...} : re) name =
      (case List.find (fn (n, _) => n = name) names of
           SOME (_, g) => SOME g
         | NONE => NONE)

  fun expandRep (r, s, groups, rep) =
      let
        val n = String.size rep
        fun grpText gid =
            if gid < 0 orelse gid >= Vector.length groups then NONE
            else
              (case Vector.sub (groups, gid) of
                   NONE => NONE
                 | SOME (st, ln) => SOME (String.substring (s, st, ln)))
        fun loop (i, acc) =
            if i >= n then String.implode (List.rev acc)
            else if String.sub (rep, i) = #"$" andalso i + 1 < n then
              let
                fun finish (text, k) = loop (k, List.rev (String.explode text) @ acc)
              in
                case String.sub (rep, i + 1) of
                    #"$" => loop (i + 2, #"$" :: acc)
                  | #"{" =>
                      let
                        fun read (j, cs) =
                            if j >= n then (String.implode (List.rev cs), j)
                            else
                              case String.sub (rep, j) of
                                  #"}" => (String.implode (List.rev cs), j + 1)
                                | c => read (j + 1, c :: cs)
                        val (name, k) = read (i + 2, [])
                        (* Parse a numeric group reference within the signed
                           32-bit range.  Int.fromString RAISES Overflow past
                           the fixed Int width (32-bit on MLton, 63-bit on
                           Poly/ML); an out-of-range reference is invalid, so we
                           map it to ~1 (nonexistent group -> dropped) rather
                           than crashing on MLton / diverging from Poly/ML. *)
                        val gid =
                            if name = "" then ~1
                            else if Char.isDigit (String.sub (name, 0)) then
                              (case IntInf.fromString name of
                                   SOME num => if num >= ~2147483648
                                                  andalso num <= 2147483647
                                               then IntInf.toInt num else ~1
                                 | NONE => ~1)
                            else (case groupName r name of SOME g => g | NONE => ~1)
                      in case grpText gid of NONE => loop (k, acc) | SOME t => finish (t, k) end
                  | c =>
                      let val gid = Char.ord c - Char.ord #"0"
                      in case grpText gid of NONE => loop (i + 2, acc) | SOME t => finish (t, i + 2) end
              end
            else loop (i + 1, String.sub (rep, i) :: acc)
      in loop (0, []) end

  fun replace r f s =
      case find r s of
          NONE => s
        | SOME m =>
            let
              val start = #start m
              val len = #len m
              val groups = #groups m
              val pre = String.substring (s, 0, start)
              val matched = String.substring (s, start, len)
              val post = String.extract (s, start + len, NONE)
            in pre ^ f (matched, groups) ^ post end

  fun replaceAll r f s =
      let
        fun build (pos, [], acc) =
              String.concat (List.rev (String.extract (s, pos, NONE) :: acc))
          | build (pos, m :: rest, acc) =
              let
                val start = #start m
                val len = #len m
                val gap = String.substring (s, pos, start - pos)
                val matched = String.substring (s, start, len)
                val rep = f (matched, #groups m)
              in build (start + len, rest, rep :: gap :: acc) end
      in build (0, findAll r s, []) end

  fun replaceStr r rep s = replaceAll r (fn (_, groups) => expandRep (r, s, groups, rep)) s

  fun split r s =
      let
        fun parts (pos, [], acc) = List.rev (String.extract (s, pos, NONE) :: acc)
          | parts (pos, m :: rest, acc) =
              parts (#start m + #len m, rest,
                     String.substring (s, pos, #start m - pos) :: acc)
      in parts (0, findAll r s, []) end
end
