(* parse.sml — surface-syntax parser producing an AST + metadata. *)

structure Parse :> sig
  type parsed =
      { ast : Ast.node
      , flags : Ast.flags
      , ngroup : int
      , names : (string * int) list
      }
  val parse : string -> parsed
end =
struct
  open Ast

  exception Syntax = Syntax

  type parsed =
      { ast : node
      , flags : flags
      , ngroup : int
      , names : (string * int) list
      }

  fun repeatExactly (_, 0) = Empty
    | repeatExactly (n, m) = Seq (List.tabulate (m, fn _ => n))

  fun repeatBounded (n, m, hi) =
      Seq (List.tabulate (m, fn _ => n)
           @ List.tabulate (hi - m, fn _ => Quest (n, Greedy)))

  fun repeatAtLeast (n, m) =
      Seq (repeatExactly (n, m) :: [Star (n, Greedy)])

  fun parse input =
      let
        val s = input
        val n = String.size s
        val groupCtr = ref 1
        val names = ref ([] : (string * int) list)

        fun peek i = if i < n then SOME (String.sub (s, i)) else NONE

        fun parseFlags chars =
            let
              fun read acc [] = acc
                | read acc (#"-" :: rest) = read acc rest
                | read acc (c :: rest) =
                    let val delta =
                            case c of
                                #"i" => {icase = true, multiline = false, dotall = false}
                              | #"m" => {icase = false, multiline = true, dotall = false}
                              | #"s" => {icase = false, multiline = false, dotall = true}
                              | _ => raise Syntax ("unknown flag " ^ String.str c)
                    in read (mergeFlags acc delta) rest end
            in read defaultFlags chars end

        fun parseRegex (i, fl) = parseAlt (i, fl)

        and parseAlt (i, fl) =
            let
              fun collect (parts, j, fj) =
                  case peek j of
                      SOME #"|" =>
                        let val (r, k, fk) = parseCat (j + 1, fj)
                        in collect (parts @ [r], k, fk) end
                    | _ => (parts, j, fj)
              val (h, i1, fl1) = parseCat (i, fl)
              val (parts, j, fj) = collect ([h], i1, fl1)
            in
              (case parts of [one] => one | xs => Alt xs, j, fj)
            end

        and parseCat (i, fl) =
            let
              fun collect (parts, j, fj) =
                  case peek j of
                      NONE => (parts, j, fj)
                    | SOME #"|" => (parts, j, fj)
                    | SOME #")" => (parts, j, fj)
                    | SOME _ =>
                        let val (r, k, fk) = parseRep (j, fj)
                        in collect (parts @ [r], k, fk) end
            in
              case peek i of
                  NONE => (Empty, i, fl)
                | SOME #"|" => (Empty, i, fl)
                | SOME #")" => (Empty, i, fl)
                | SOME _ =>
                    let val (parts, j, fj) = collect ([], i, fl)
                    in (case parts of [one] => one | xs => Seq xs, j, fj) end
            end

        and parseRep (i, fl) =
            let val (atom, i1, fl1) = parseAtom (i, fl)
                fun more (acc, j, fj, q) =
                    case peek j of
                        SOME #"*" =>
                          (case peek (j + 1) of
                               SOME #"?" => more (Star (acc, Lazy), j + 2, fj, q)
                             | _ => more (Star (acc, Greedy), j + 1, fj, q))
                      | SOME #"+" =>
                          (case peek (j + 1) of
                               SOME #"?" => more (Plus (acc, Lazy), j + 2, fj, q)
                             | _ => more (Plus (acc, Greedy), j + 1, fj, q))
                      | SOME #"?" =>
                          (case peek (j + 1) of
                               SOME #"?" => more (Quest (acc, Lazy), j + 2, fj, q)
                             | _ => more (Quest (acc, Greedy), j + 1, fj, q))
                      | SOME #"{" =>
                          (case parseBrace (j + 1) of
                               SOME (lo, hiOpt, k) =>
                                 let val r =
                                       case hiOpt of
                                           NONE => repeatAtLeast (acc, lo)
                                         | SOME NONE => repeatExactly (acc, lo)
                                         | SOME (SOME hi) =>
                                             if hi < lo
                                             then raise Syntax
                                                    "quantifier range {m,n} has m > n"
                                             else repeatBounded (acc, lo, hi)
                                 in more (r, k, fj, q) end
                             | NONE => (acc, j, fj))
                      | _ => (acc, j, fj)
            in more (atom, i1, fl1, Greedy) end

        and parseBrace i =
            let
              fun digits (j, acc, seen) =
                  case peek j of
                      SOME c =>
                        if Char.isDigit c
                        then digits (j + 1,
                                     acc * 10 + (Char.ord c - Char.ord #"0"),
                                     true)
                        else (j, acc, seen)
                    | NONE => (j, acc, seen)
              val (j1, lo, sawLo) = digits (i, 0, false)
            in
              if not sawLo then NONE
              else case peek j1 of
                       SOME #"}" => SOME (lo, SOME NONE, j1 + 1)
                     | SOME #"," =>
                         (case peek (j1 + 1) of
                              SOME #"}" => SOME (lo, NONE, j1 + 2)
                            | _ =>
                                let val (j2, hi, sawHi) = digits (j1 + 1, 0, false)
                                in if sawHi
                                   then (case peek j2 of
                                             SOME #"}" =>
                                               SOME (lo, SOME (SOME hi), j2 + 1)
                                           | _ => NONE)
                                   else NONE
                                end)
                     | _ => NONE
            end

        and parseAtom (i, fl) =
            case peek i of
                NONE => raise Syntax "unexpected end of pattern"
              | SOME #"(" => parseGroup (i + 1, fl)
              | SOME #"[" => parseClass (i + 1, fl)
              | SOME #"^" => (Anchor Bol, i + 1, fl)
              | SOME #"$" => (Anchor Eol, i + 1, fl)
              | SOME #"." => (Dot, i + 1, fl)
              | SOME #"\\" => parseEscape (i + 1, fl)
              | SOME #")" => raise Syntax "unexpected )"
              | SOME #"*" => raise Syntax "nothing to repeat"
              | SOME #"+" => raise Syntax "nothing to repeat"
              | SOME #"?" => raise Syntax "nothing to repeat"
              | SOME #"|" => raise Syntax "empty alternative"
              | SOME c => (Char c, i + 1, fl)

        and parseGroup (i, fl) =
            case peek i of
                SOME #"?" =>
                  let
                    fun readUntil close j acc =
                        case peek j of
                            SOME c =>
                              if c = close
                              then (String.implode (List.rev acc), j + 1)
                              else readUntil close (j + 1) (c :: acc)
                          | NONE => raise Syntax "unterminated group modifier"
                    val (spec, j) =
                        case peek (i + 1) of
                            SOME #":" => ("", i + 2)
                          | SOME #"<" =>
                              let val (name, k) = readUntil #">" (i + 2) []
                              in ("<" ^ name, k) end
                          | SOME #"P" =>
                              (case peek (i + 2) of
                                   SOME #"<" =>
                                     let val (name, k) = readUntil #">" (i + 3) []
                                     in ("<" ^ name, k) end
                                 | _ => raise Syntax "invalid named group")
                          | SOME c =>
                              if Char.isAlpha c
                              then
                                let
                                  fun flagChars j acc =
                                      case peek j of
                                          SOME c' =>
                                            if Char.isAlpha c' orelse c' = #"-"
                                            then flagChars (j + 1) (c' :: acc)
                                            else (List.rev acc, j)
                                        | NONE => (List.rev acc, j)
                                  val (chars, k) = flagChars (i + 1) [c]
                                in (String.implode chars, k) end
                              else raise Syntax "invalid group"
                          | NONE => raise Syntax "unterminated group"
                  in
                    case spec of
                        "" =>
                          let val (r, k, fk) = parseRegex (j, fl)
                          in case peek k of
                                 SOME #")" => (NoCap r, k + 1, fk)
                               | _ => raise Syntax "missing )"
                          end
                      | s =>
                          if String.sub (s, 0) = #"<"
                          then
                            let
                              val name = String.substring (s, 1, String.size s - 1)
                              val gid = !groupCtr before groupCtr := !groupCtr + 1
                              val _ = names := (name, gid) :: !names
                              val (r, k, fk) = parseRegex (j, fl)
                            in case peek k of
                                   SOME #")" =>
                                     (NamedCap (name, gid, r), k + 1, fk)
                                 | _ => raise Syntax "missing )"
                            end
                          else if Char.isAlpha (String.sub (s, 0))
                          then
                            let val fl' = parseFlags (String.explode s)
                                val (r, k, fk) = parseRegex (j, fl')
                            in case peek k of
                                   SOME #")" => (r, k + 1, fk)
                                 | _ => raise Syntax "missing )"
                            end
                          else raise Syntax "invalid group"
                  end
              | _ =>
                  let
                    val gid = !groupCtr before groupCtr := !groupCtr + 1
                    val (r, j, fj) = parseRegex (i, fl)
                  in case peek j of
                         SOME #")" => (Cap (gid, r), j + 1, fj)
                       | _ => raise Syntax "missing )"
                  end

        and parseEscape (i, fl) =
            case peek i of
                NONE => raise Syntax "trailing backslash"
              | SOME c =>
                  (case c of
                       #"d" => (Class ("\\d", digitPred), i + 1, fl)
                     | #"D" => (Class ("\\D", fn x => not (digitPred x)), i + 1, fl)
                     | #"w" => (Class ("\\w", wordPred), i + 1, fl)
                     | #"W" => (Class ("\\W", fn x => not (wordPred x)), i + 1, fl)
                     | #"s" => (Class ("\\s", spacePred), i + 1, fl)
                     | #"S" => (Class ("\\S", fn x => not (spacePred x)), i + 1, fl)
                     | #"A" => (Anchor Bos, i + 1, fl)
                     | #"z" => (Anchor Eos, i + 1, fl)
                     | #"b" => (Anchor WordB, i + 1, fl)
                     | #"B" => (Anchor NotWordB, i + 1, fl)
                     | _ => (Char c, i + 1, fl))

        and parseClass (i, fl) =
            let
              val (neg, i0) =
                  case peek i of SOME #"^" => (true, i + 1) | _ => (false, i)
              fun collect (ranges, j) =
                  case peek j of
                      NONE => raise Syntax "unterminated character class"
                    | SOME #"]" => (List.rev ranges, j + 1)
                    | SOME c =>
                        (case (peek (j + 1), peek (j + 2)) of
                             (SOME #"-", SOME c2) =>
                               if c2 = #"]"
                               then collect ((c, c) :: ranges, j + 1)
                               else collect ((c, c2) :: ranges, j + 3)
                           | _ => collect ((c, c) :: ranges, j + 1))
              val (ranges, j) = collect ([], i0)
              val label =
                  (if neg then "[^" else "[")
                  ^ String.concat
                      (List.map (fn (a, b) => String.str a ^ "-" ^ String.str b) ranges)
                  ^ "]"
              fun inClass ch = List.exists (fn (a, b) => a <= ch andalso ch <= b) ranges
              val pred = if neg then fn ch => not (inClass ch) else inClass
            in (Class (label, pred), j, fl) end

        val (r0, j, fl0) =
            case peek 0 of
                SOME #"(" =>
                  (case peek 1 of
                       SOME #"?" =>
                         let
                           fun flagStart i acc =
                               case peek i of
                                   SOME c =>
                                     if Char.isAlpha c orelse c = #"-"
                                     then flagStart (i + 1) (c :: acc)
                                     else (List.rev acc, i)
                                 | NONE => (List.rev acc, i)
                           val (chars, k) = flagStart 2 []
                           val fl' = parseFlags chars
                         in
                           if peek k = SOME #")"
                           then parseRegex (k + 1, fl')
                           else parseRegex (0, defaultFlags)
                         end
                     | _ => parseRegex (0, defaultFlags))
              | _ => parseRegex (0, defaultFlags)
      in
        if j = n then
          { ast = r0
          , flags = fl0
          , ngroup = !groupCtr - 1
          , names = List.rev (!names)
          }
        else raise Syntax ("unexpected trailing input at " ^ Int.toString j)
      end
end
