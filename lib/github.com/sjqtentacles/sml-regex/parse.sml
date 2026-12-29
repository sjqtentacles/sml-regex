(* parse.sml — surface-syntax parser producing an AST + metadata.

   Flags are resolved here: they are scoped to the enclosing group, and the AST
   already spells out their effect (folded sets, line or text anchors). *)

structure Parse :> sig
  type parsed =
      { ast : Ast.node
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
      , ngroup : int
      , names : (string * int) list
      }

  (* Largest repeat count accepted in {m}, {m,} and {m,n}. *)
  val maxRepeat = 1000

  fun repeatExactly (_, 0) = Empty
    | repeatExactly (n, m) = Seq (List.tabulate (m, fn _ => n))

  (* The optional part nests, x(x(x)?)?, so that a lazy repeat tries every way
     to match k copies before any way to match k + 1. *)
  fun repeatBounded (n, m, hi, q) =
      let
        fun optional 0 = Empty
          | optional 1 = Quest (n, q)
          | optional k = Quest (Seq [n, optional (k - 1)], q)
      in Seq [repeatExactly (n, m), optional (hi - m)] end

  fun repeatAtLeast (n, 0, q) = Star (n, q)
    | repeatAtLeast (n, m, q) = Seq [repeatExactly (n, m - 1), Plus (n, q)]

  datatype escape = Lit of char | Set of char -> bool

  fun foldPred ({icase, ...} : flags) pred =
      if icase then fn c => pred c orelse pred (icaseChar c) else pred

  fun literal (c, fl : flags) =
      if #icase fl andalso Char.isAlpha c
      then Class (String.str c, foldPred fl (fn x => x = c))
      else Char c

  fun validName name =
      name <> "" andalso not (Char.isDigit (String.sub (name, 0)))
      andalso List.all isWord (String.explode name)

  fun parse input =
      let
        val s = input
        val n = String.size s
        val groupCtr = ref 1
        val names = ref ([] : (string * int) list)

        fun peek i = if i < n then SOME (String.sub (s, i)) else NONE

        (* Read "i", "ms-i" and the like from j, applying them to fl. Returns the
           new flags and the index of the closing ')' or ':'. *)
        fun parseFlags (j, fl) =
            let
              fun set (c, {icase, multiline, dotall} : flags, on) =
                  case c of
                      #"i" => {icase = on, multiline = multiline, dotall = dotall}
                    | #"m" => {icase = icase, multiline = on, dotall = dotall}
                    | #"s" => {icase = icase, multiline = multiline, dotall = on}
                    | _ => raise Syntax ("unknown flag " ^ String.str c)
              fun read (j, fl, on, needFlag) =
                  case peek j of
                      NONE => raise Syntax "unterminated group"
                    | SOME c =>
                        if c = #")" orelse c = #":"
                        then if needFlag then raise Syntax "missing flag after -"
                             else (fl, j)
                        else if c = #"-" andalso on then read (j + 1, fl, false, true)
                        else if Char.isAlpha c
                        then read (j + 1, set (c, fl, on), on, false)
                        else raise Syntax "invalid group"
            in read (j, fl, true, false) end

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
                                 let
                                   val (quant, k') =
                                       if peek k = SOME #"?" then (Lazy, k + 1)
                                       else (Greedy, k)
                                   fun limit m =
                                       if m > maxRepeat
                                       then raise Syntax "repeat count above 1000"
                                       else ()
                                   val () = limit lo
                                   val r =
                                       case hiOpt of
                                           NONE => repeatAtLeast (acc, lo, quant)
                                         | SOME NONE => repeatExactly (acc, lo)
                                         | SOME (SOME hi) =>
                                             ( limit hi
                                             ; if hi < lo
                                               then raise Syntax
                                                      "quantifier range {m,n} has m > n"
                                               else repeatBounded (acc, lo, hi, quant))
                                 in more (r, k', fj, q) end
                             | NONE => (acc, j, fj))
                      | _ => (acc, j, fj)
            in more (atom, i1, fl1, Greedy) end

        and parseBrace i =
            let
              (* Counts saturate just above maxRepeat, so they cannot overflow. *)
              fun digits (j, acc, seen) =
                  case peek j of
                      SOME c =>
                        if Char.isDigit c
                        then digits (j + 1,
                                     Int.min (maxRepeat + 1,
                                              acc * 10 + (Char.ord c - Char.ord #"0")),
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
              | SOME #"^" =>
                  (Anchor (if #multiline fl then Bol else Bos), i + 1, fl)
              | SOME #"$" =>
                  (Anchor (if #multiline fl then Eol else Eos), i + 1, fl)
              | SOME #"." =>
                  (if #dotall fl then Class (".", fn _ => true) else Dot, i + 1, fl)
              | SOME #"\\" => parseEscape (i + 1, fl)
              | SOME #")" => raise Syntax "unexpected )"
              | SOME #"*" => raise Syntax "nothing to repeat"
              | SOME #"+" => raise Syntax "nothing to repeat"
              | SOME #"?" => raise Syntax "nothing to repeat"
              | SOME #"|" => raise Syntax "empty alternative"
              | SOME c => (literal (c, fl), i + 1, fl)

        (* Body of a group: flags set inside end with it. *)
        and parseBody (i, fl) =
            let val (r, k, _) = parseRegex (i, fl)
            in case peek k of
                   SOME #")" => (r, k + 1)
                 | _ => raise Syntax "missing )"
            end

        and parseNamed (i, fl) =
            let
              fun close j =
                  case peek j of
                      SOME #">" => j
                    | SOME _ => close (j + 1)
                    | NONE => raise Syntax "unterminated group modifier"
              val j = close i
              val name = String.substring (s, i, j - i)
              val () =
                  if not (validName name) then raise Syntax "invalid group name"
                  else if List.exists (fn (x, _) => x = name) (!names)
                  then raise Syntax ("duplicate group name " ^ name)
                  else ()
              val gid = !groupCtr before groupCtr := !groupCtr + 1
              val () = names := (name, gid) :: !names
              val (r, k) = parseBody (j + 1, fl)
            in (NamedCap (name, gid, r), k, fl) end

        and parseGroup (i, fl) =
            case peek i of
                SOME #"?" =>
                  (case (peek (i + 1), peek (i + 2)) of
                       (SOME #":", _) =>
                         let val (r, k) = parseBody (i + 2, fl) in (NoCap r, k, fl) end
                     | (SOME #"=", _) => raise Syntax "lookaround is not supported"
                     | (SOME #"!", _) => raise Syntax "lookaround is not supported"
                     | (SOME #"<", SOME #"=") => raise Syntax "lookaround is not supported"
                     | (SOME #"<", SOME #"!") => raise Syntax "lookaround is not supported"
                     | (SOME #"<", _) => parseNamed (i + 2, fl)
                     | (SOME #"P", SOME #"<") => parseNamed (i + 3, fl)
                     | (SOME #"P", _) => raise Syntax "invalid named group"
                     | (SOME c, _) =>
                         if Char.isAlpha c orelse c = #"-"
                         then
                           let val (fl', j) = parseFlags (i + 1, fl)
                           in
                             if peek j = SOME #")" then (Empty, j + 1, fl')
                             else let val (r, k) = parseBody (j + 1, fl')
                                  in (NoCap r, k, fl) end
                           end
                         else raise Syntax "invalid group"
                     | (NONE, _) => raise Syntax "unterminated group")
              | _ =>
                  let
                    val gid = !groupCtr before groupCtr := !groupCtr + 1
                    val (r, k) = parseBody (i, fl)
                  in (Cap (gid, r), k, fl) end

        (* The escapes shared by atoms and bracket classes; i is the index after
           the backslash. *)
        and readEscape i =
            let
              fun digitsAt (ok, j, limit) =
                  if j < limit andalso (case peek j of SOME c => ok c | NONE => false)
                  then digitsAt (ok, j + 1, limit) else j
              fun number (radix, a, b) =
                  valOf (StringCvt.scanString (Int.scan radix) (String.substring (s, a, b - a)))
            in
              case peek i of
                  NONE => raise Syntax "trailing backslash"
                | SOME c =>
                    (case c of
                         #"d" => (Set digitPred, i + 1)
                       | #"D" => (Set (not o digitPred), i + 1)
                       | #"w" => (Set wordPred, i + 1)
                       | #"W" => (Set (not o wordPred), i + 1)
                       | #"s" => (Set spacePred, i + 1)
                       | #"S" => (Set (not o spacePred), i + 1)
                       | #"n" => (Lit #"\n", i + 1)
                       | #"t" => (Lit #"\t", i + 1)
                       | #"r" => (Lit #"\r", i + 1)
                       | #"f" => (Lit #"\f", i + 1)
                       | #"v" => (Lit #"\v", i + 1)
                       | #"a" => (Lit #"\a", i + 1)
                       | #"e" => (Lit #"\027", i + 1)
                       | #"0" =>
                           (* \0 and up to two more octal digits, as in Perl *)
                           let val j = digitsAt (fn x => x >= #"0" andalso x <= #"7",
                                                 i + 1, i + 3)
                           in (Lit (Char.chr (number (StringCvt.OCT, i, j))), j) end
                       | #"x" =>
                           if digitsAt (Char.isHexDigit, i + 1, i + 3) = i + 3
                           then (Lit (Char.chr (number (StringCvt.HEX, i + 1, i + 3))), i + 3)
                           else raise Syntax "\\x needs two hex digits"
                       | _ =>
                           if c = #"k" orelse Char.isDigit c
                           then raise Syntax "backreferences are not supported"
                           else if Char.isAlpha c
                           then raise Syntax ("unknown escape \\" ^ String.str c)
                           else (Lit c, i + 1))
            end

        and parseEscape (i, fl) =
            case peek i of
                SOME #"A" => (Anchor Bos, i + 1, fl)
              | SOME #"z" => (Anchor Eos, i + 1, fl)
              | SOME #"b" => (Anchor WordB, i + 1, fl)
              | SOME #"B" => (Anchor NotWordB, i + 1, fl)
              | _ =>
                  (case readEscape i of
                       (Lit c, j) => (literal (c, fl), j, fl)
                     | (Set p, j) => (Class (String.substring (s, i - 1, j - i + 1), p), j, fl))

        and parseClass (i, fl) =
            let
              val (neg, i0) =
                  case peek i of SOME #"^" => (true, i + 1) | _ => (false, i)
              fun item j =
                  case peek j of
                      NONE => raise Syntax "unterminated character class"
                    | SOME #"\\" =>
                        if peek (j + 1) = SOME #"b" then (Lit #"\b", j + 2)
                        else readEscape (j + 1)
                    | SOME c => (Lit c, j + 1)
              fun toPred (Lit c) = (fn ch => ch = c)
                | toPred (Set p) = p
              (* A ']' in first position is a member, not the end. A '-' next to
                 a shorthand class or at either end is a literal. *)
              fun collect (preds, j) =
                  if peek j = SOME #"]" andalso j > i0 then (List.rev preds, j + 1)
                  else
                    case item j of
                        (Lit lo, k) =>
                          if peek k = SOME #"-" andalso peek (k + 1) <> SOME #"]"
                          then
                            (case item (k + 1) of
                                 (Lit hi, k') =>
                                   if hi < lo
                                   then raise Syntax "reversed range in character class"
                                   else collect ((fn ch => lo <= ch andalso ch <= hi) :: preds, k')
                               | (Set p, k') =>
                                   collect (p :: toPred (Lit #"-") :: toPred (Lit lo) :: preds, k'))
                          else collect (toPred (Lit lo) :: preds, k)
                      | (set, k) => collect (toPred set :: preds, k)
              val (preds, j) = collect ([], i0)
              (* Case folding applies to the members, before any negation. *)
              val inClass = foldPred fl (fn ch => List.exists (fn p => p ch) preds)
              val pred = if neg then not o inClass else inClass
            in (Class (String.substring (s, i - 1, j - i + 1), pred), j, fl) end

        val (r0, j, _) = parseRegex (0, defaultFlags)
      in
        if j = n then
          { ast = r0
          , ngroup = !groupCtr - 1
          , names = List.rev (!names)
          }
        else raise Syntax ("unexpected trailing input at " ^ Int.toString j)
      end
end
