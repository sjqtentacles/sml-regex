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

  (* Template grammar: "$$" is a dollar sign; "$" and digits is a numbered group,
     taking as many digits as still name an existing group; "${digits}" and
     "${name}" are explicit. A group that does not exist or did not take part
     expands to nothing. Any other "$" is literal. *)
  fun expandRep (r, s, groups, rep) =
      let
        val n = String.size rep
        val ngroups = Vector.length groups
        fun digitAt i =
            if i < n andalso Char.isDigit (String.sub (rep, i))
            then SOME (Char.ord (String.sub (rep, i)) - Char.ord #"0")
            else NONE
        fun grpText gid =
            if gid < 0 orelse gid >= ngroups then ""
            else
              (case Vector.sub (groups, gid) of
                   NONE => ""
                 | SOME (st, ln) => String.substring (s, st, ln))
        (* Stops as soon as the number exceeds the group count, so an oversized
           reference cannot overflow. *)
        fun numbered name =
            let
              fun go ([], gid) = gid
                | go (c :: cs, gid) =
                    let val gid' = gid * 10 + (Char.ord c - Char.ord #"0")
                    in if gid' >= ngroups then ~1 else go (cs, gid') end
            in go (String.explode name, 0) end
        (* A name can belong to several groups, as in (?<n>a)|(?<n>b): the first
           one that took part counts. *)
        fun named name =
            if name <> "" andalso List.all Char.isDigit (String.explode name)
            then grpText (numbered name)
            else
              case List.find (fn (x, g) => x = name andalso Option.isSome (Vector.sub (groups, g)))
                             (#names r) of
                  SOME (_, g) => grpText g
                | NONE => ""
        fun extend (gid, i) =
            case digitAt i of
                SOME d =>
                  if gid > 0 andalso gid < ngroups andalso gid * 10 + d < ngroups
                  then extend (gid * 10 + d, i + 1)
                  else (gid, i)
              | NONE => (gid, i)
        fun closing i =
            if i >= n then NONE
            else if String.sub (rep, i) = #"}" then SOME i
            else closing (i + 1)
        fun loop (i, acc) =
            if i >= n then String.concat (List.rev acc)
            else if String.sub (rep, i) = #"$" andalso i + 1 < n then
              case String.sub (rep, i + 1) of
                  #"$" => loop (i + 2, "$" :: acc)
                | #"{" =>
                    (case closing (i + 2) of
                         SOME k =>
                           loop (k + 1, named (String.substring (rep, i + 2, k - i - 2)) :: acc)
                       | NONE => loop (i + 1, "$" :: acc))
                | _ =>
                    (case digitAt (i + 1) of
                         SOME d =>
                           let val (gid, k) = extend (d, i + 2)
                           in loop (k, grpText gid :: acc) end
                       | NONE => loop (i + 1, "$" :: acc))
            else loop (i + 1, String.str (String.sub (rep, i)) :: acc)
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
