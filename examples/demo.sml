(* demo.sml - a Perl-style regex engine (Thompson NFA + Pike VM): exercises
   compilation, anchored matching, numbered/named capture groups, unanchored
   search, template-based replacement, and splitting. Deterministic:
   identical output on every run and both compilers. *)

structure R = Regex

val () = print "Pike-VM regex engine (sml-regex)\n\n"

val () = print ("  matchStr \"[a-z]+\" \"hello\"      = " ^ Bool.toString (R.matchStr "[a-z]+" "hello") ^ "\n")
val dateRe = R.compile "\\d{4}-\\d{2}-\\d{2}"
val () = print ("  matches \"2024-03-15\"           = " ^ Bool.toString (R.matches dateRe "2024-03-15") ^ "\n")
val () = print ("  matches \"2024-03-15 \"          = " ^ Bool.toString (R.matches dateRe "2024-03-15 ") ^ "\n")

val re = R.compile "(?<year>\\d{4})-(?<month>\\d{2})-(?<day>\\d{2})"
val hay = "Meeting on 2024-03-15 and again on 2024-12-01."
val () = print "\nPattern: (?<year>\\d{4})-(?<month>\\d{2})-(?<day>\\d{2})\n"
val () = print ("  nGroups                        = " ^ Int.toString (R.nGroups re) ^ "\n")
val () = print ("  groupName \"month\"              = "
              ^ (case R.groupName re "month" of SOME i => Int.toString i | NONE => "?") ^ "\n")

val () =
  case R.find re hay of
    NONE => print "  find: no match\n"
  | SOME {start, len, ...} =>
      print ("  find: start=" ^ Int.toString start ^ " len=" ^ Int.toString len
            ^ " -> \"" ^ String.substring (hay, start, len) ^ "\"\n")

val all = R.findAll re hay
val () = print ("  findAll count                  = " ^ Int.toString (List.length all) ^ "\n")

val () = print ("\n  replaceStr \"${month}/${day}/${year}\" -> " ^ R.replaceStr re "${month}/${day}/${year}" hay ^ "\n")

val parts = R.split (R.compile ",\\s*") "red, green,  blue,orange"
val () = print ("  split \",\\\\s*\"                  = [" ^ String.concatWith "|" parts ^ "]\n")
