(* Tests for sml-regex — Thompson NFA + Pike VM engine. *)

structure Tests =
struct
  open Harness

  structure R = Regex
  structure D = Rederiv

  fun spanEq (a, b) =
      case (a, b) of
          (NONE, NONE) => true
        | (SOME x, SOME y) => #start x = #start y andalso #len x = #len y
        | _ => false

  fun grpEq (NONE, NONE) = true
    | grpEq (SOME (s1, l1), SOME (s2, l2)) = s1 = s2 andalso l1 = l2
    | grpEq _ = false

  fun groupAt (groups, i) = Vector.sub (groups, i)

  fun run () =
  let
    (* ==== 1. Parser: literals, concat, |, quantifiers, groups, Syntax ==== *)
    val () = section "parser"
    val () = check "literal ab matches" (R.matchStr "ab" "ab")
    val () = check "concat abc" (R.matchStr "abc" "abc")
    val () = check "alt cat|dog" (R.matchStr "cat|dog" "dog")
    val () = check "star a*" (R.matchStr "a*" "aaa")
    val () = check "plus a+" (R.matchStr "a+" "aaa")
    val () = check "quest ab?c" (R.matchStr "ab?c" "ac")
    val () = check "group (ab)+" (R.matchStr "(ab)+" "abab")
    val () = check "unbalanced paren raises Syntax"
                   ((ignore (R.compile "(ab"); false) handle R.Syntax _ => true)
    val () = check "nothing-to-repeat raises Syntax"
                   ((ignore (R.compile "*a"); false) handle R.Syntax _ => true)

    (* ==== 2. Character classes and shorthands ==== *)
    val () = section "classes"
    val () = check "[abc]+ matches bca" (R.matchStr "[abc]+" "bca")
    val () = check "[a-z]+ matches hello" (R.matchStr "[a-z]+" "hello")
    val () = check "[^0-9]+ rejects digit" (not (R.matchStr "[^0-9]+" "ab1"))
    val () = check "\\d+ matches 2026" (R.matchStr "\\d+" "2026")
    val () = check "\\w+ matches foo_1" (R.matchStr "\\w+" "foo_1")
    val () = check "\\s matches space" (R.matchStr "\\s" " ")
    val () = check "\\D rejects digit" (not (R.matchStr "\\D" "5"))

    (* ==== 3. NFA compile invariants (via introspection) ==== *)
    val () = section "nfa invariants"
    val re1 = R.compile "a(b)c"
    val () = check "two capture groups reported" (R.nGroups re1 = 1)
    val re2 = R.compile "(?:x)(?<n>y)"
    val () = check "named group lookup" (R.groupName re2 "n" = SOME 1)
    val () = check "non-capturing does not add extra name" (R.groupName re2 "x" = NONE)

    (* ==== 4. PikeVM anchored matches ==== *)
    val () = section "anchored matches"
    val () = check "(a|b)*abb whole string" (R.matchStr "(a|b)*abb" "aabb")
    val () = check "matches rejects partial" (not (R.matches (R.compile "ab") "abc"))
    val () = check "dot any char" (R.matchStr "a.c" "axc")
    val () = check "escape literal star" (R.matchStr "a\\*b" "a*b")

    (* ==== 5. Captures (numbered + named) ==== *)
    val () = section "captures"
    val () = check "numbered group span"
                   (case R.find (R.compile "(a)(b+)") "xabbby" of
                        SOME {start, len, groups} =>
                          start = 1 andalso len = 4
                          andalso grpEq (groupAt (groups, 1), SOME (1, 1))
                          andalso grpEq (groupAt (groups, 2), SOME (2, 3))
                      | NONE => false)
    val () = check "named group in find"
                   (case R.find (R.compile "x(?<id>[0-9]+)y") "x123y" of
                        SOME {groups, ...} =>
                          grpEq (groupAt (groups, 1), SOME (1, 3))
                      | NONE => false)

    (* ==== 6. Greedy vs lazy; ordered alternation (Perl, not longest) ==== *)
    val () = section "greedy and alternation"
    val () = check "ordered alt a|aa picks first branch"
                   (case R.find (R.compile "a|aa") "aaa" of
                        SOME m => #start m = 0 andalso #len m = 1
                      | NONE => false)
    val () = check "greedy a+ takes three"
                   (case R.find (R.compile "a+") "baaab" of
                        SOME m => #start m = 1 andalso #len m = 3
                      | NONE => false)
    val () = check "lazy a+? stops at one"
                   (case R.find (R.compile "a+?b") "aaab" of
                        SOME m => #start m = 0 andalso #len m = 4
                      | NONE => false)
    val () = check "lazy star .*? short match"
                   (case R.find (R.compile "x.*?y") "xaby" of
                        SOME m => #len m = 4
                      | NONE => false)

    (* ==== 7. Anchors and flags ==== *)
    val () = section "anchors and flags"
    val () = check "^abc anchored at start" (R.matchStr "^abc" "abc")
    val () = check "^abc rejects offset" (not (R.matchStr "^abc" "xabc"))
    val () = check "$ end anchor" (R.matchStr "abc$" "abc")
    val () = check "\\A whole start" (R.matchStr "\\Aab" "ab")
    val () = check "\\z whole end" (R.matchStr "ab\\z" "ab")
    val () = check "\\b word boundary"
                   (R.find (R.compile "\\bcat\\b") "the cat sat" <> NONE)
    val () = check "(?i) case fold" (R.matchStr "(?i)AbC" "abc")
    val () = check "(?m) ^ line start"
                   (case R.find (R.compile "(?m)^b") "a\nb" of
                        SOME m => #start m = 2
                      | NONE => false)
    val () = check "(?s) dot matches newline" (R.matchStr "(?s).+" "a\nb")

    (* ==== 8. find / findAll with captures ==== *)
    val () = section "find and findAll"
    val () = check "find no match" (R.find (R.compile "z") "abc" = NONE)
    val () = check "findAll three a's"
                   (List.map (fn m => (#start m, #len m))
                             (R.findAll (R.compile "a") "aXaXa")
                    = [(0,1),(2,1),(4,1)])
    val () = check "findAll non-overlap"
                   (List.map (fn m => (#start m, #len m))
                             (R.findAll (R.compile "a+") "aabbaaa")
                    = [(0,2),(4,3)])

    (* ==== 9. replace / replaceAll / replaceStr / split ==== *)
    val () = section "replace and split"
    val () = check "replace first only"
                   (R.replace (R.compile "a+") (fn (m, _) => "X") "aa b aa"
                    = "X b aa")
    val () = check "replaceAll all"
                   (R.replaceAll (R.compile "a+") (fn (_, _) => "X") "aa b aa"
                    = "X b X")
    val () = check "replaceStr $1 expansion"
                   (R.replaceStr (R.compile "(a)(b+)") "$2-$1" "xabbby" = "xbbb-ay")
    val () = check "replaceStr ${name}"
                   (R.replaceStr (R.compile "(?<x>a+)") "${x}!" "baa" = "baa!")
    (* An oversized numeric ${n} group reference must not raise Overflow on
       32-bit int (MLton) nor diverge from Poly/ML: it is out of range, so it
       expands to nothing (same as any nonexistent group), and the rest of the
       template is preserved. *)
    val () = check "replaceStr oversized ${99999999999} dropped"
                   (R.replaceStr (R.compile "(a)(b+)") "[${99999999999}]" "xabbby"
                    = "x[]y")
    val () = check "replaceStr ${2147483648} (2^31) dropped"
                   (R.replaceStr (R.compile "(a)(b+)") "[${2147483648}]" "xabbby"
                    = "x[]y")
    val () = check "replaceStr oversized ref keeps valid $1"
                   (R.replaceStr (R.compile "(a)(b+)") "$1${99999999999}" "xabbby"
                    = "xay")
    val () = check "split on comma"
                   (R.split (R.compile ",") "a,b,c" = ["a","b","c"])

    (* ==== 10. Linear-time sanity (a*a*...a*b) ==== *)
    val () = section "linear time"
    val k = 12
    val pat = String.concat (List.tabulate (k, fn _ => "a*")) ^ "b"
    val longAs = String.implode (List.tabulate (300, fn _ => #"a"))
    val () = check "pathological rejects without blowup"
                   (not (R.matchStr pat longAs))
    val () = check "pathological accepts with trailing b"
                   (R.matchStr pat (longAs ^ "b"))
    val () = check "pathological completes at 2x input"
                   (not (R.matchStr pat (String.implode (List.tabulate (600, fn _ => #"a")))))

    (* ==== 11. Parity vs sml-rederiv where semantics agree ==== *)
    val () = section "rederiv parity"
    val () = check "parity (a|b)*abb"
                   (R.matchStr "(a|b)*abb" "babbabb"
                    = D.matchStr "(a|b)*abb" "babbabb")
    val () = check "parity classes"
                   (R.matchStr "[0-9]{3}" "123" = D.matchStr "[0-9]{3}" "123")
    val () = check "parity ident"
                   (R.matchStr "[a-zA-Z_][a-zA-Z0-9_]*" "foo_bar1"
                    = D.matchStr "[a-zA-Z_][a-zA-Z0-9_]*" "foo_bar1")
    val () = check "ordered alt differs from rederiv longest"
                   (spanEq (R.find (R.compile "a|aa") "aaa",
                            D.find (D.compile "a|aa") "aaa")
                    = false)

    (* ==== 12. (?i) applies to [a-z] character classes ==== *)
    val () = section "icase charclass fix"
    val () = check "(?i)[a-z] matches uppercase A"
                   (R.matchStr "(?i)[a-z]+" "ABC")
    val () = check "(?i)[a-z] matches mixed case"
                   (R.matchStr "(?i)[a-z]+" "Hello")
    val () = check "(?i)[A-Z] matches lowercase"
                   (R.matchStr "(?i)[A-Z]+" "hello")
    val () = check "(?i)[a-z] does NOT match digits"
                   (not (R.matchStr "(?i)[a-z]+" "123"))

    (* Expected values from here on are Perl's. *)
    val int = Int.toString
    fun span (st, ln) = "(" ^ int st ^ "," ^ int ln ^ ")"
    fun syntaxOr f = f () handle R.Syntax msg => "Syntax: " ^ msg
    (* overall span and every group span of `find`, "-" for an unused group *)
    fun find pat s =
        syntaxOr (fn () =>
          case R.find (R.compile pat) s of
              NONE => "none"
            | SOME {groups, ...} =>
                Vector.foldr (fn (g, acc) => (case g of NONE => "-" | SOME x => span x) ^ acc)
                             "" groups)
    fun full pat s = syntaxOr (fn () => Bool.toString (R.matchStr pat s))
    fun findIs name pat s expected = checkString name (expected, find pat s)
    fun fullIs name pat s expected = checkString name (expected, full pat s)
    fun rejects name pat msg = checkString name ("Syntax: " ^ msg, find pat "")

    (* ==== 13. Leftmost-first spans ==== *)
    val () = section "leftmost-first search"
    val () = findIs "alternation does not shorten [0-9]+" "[0-9]+|x" "123" "(0,3)"
    val () = findIs "greedy star over alternation" "(a|b)*" "ab" "(0,2)(1,1)"
    val () = findIs "greedy part after a lazy one" "a+?b*" "abb" "(0,3)"
    val () = findIs "first alternative beats a longer end" "a*(?:ab)?" "aab" "(0,2)"
    val () = findIs "lazy plus takes one" "a+?" "aaa" "(0,1)"
    val () = findIs "lazy star takes none" "a*?" "aaa" "(0,0)"
    val () = findIs "lazy quest" "ab??" "ab" "(0,1)"
    val () = findIs "lazy stops at the first end" "x.*?y" "xayby" "(0,3)"
    val () = findIs "greedy goes to the last end" "x.*y" "xayby" "(0,5)"
    val () = findIs "later alternative when the first fails" "a(?:b|bc)d" "abcd" "(0,4)"
    val () = findIs "empty first alternative in a star" "(?:|a)*" "aa" "(0,0)"
    val () = fullIs "whole match still tries every path" "a|aa" "aa" "true"
    val () = checkString "findAll with alternation"
               ("(0,3)(4,1)(6,2)",
                String.concat (List.map (fn m => span (#start m, #len m))
                                 (R.findAll (R.compile "[0-9]+|x") "123 x 45")))

    (* ==== 14. Lazy quantifiers inside groups ==== *)
    val () = section "lazy quantifier at the end of a group"
    val () = fullIs "(a+?)b" "(a+?)b" "aab" "true"
    val () = findIs "quoted string" "\"(.*?)\"" "say \"hi\"" "(4,4)(5,2)"
    val () = findIs "lazy group in a star" "(a*?b)*" "abaab" "(0,5)(2,3)"
    val () = checkStringList "split with a lazy group"
               (["", "x"], R.split (R.compile "(\\w+?)@") "bob@x")

    (* ==== 15. Capture priority ==== *)
    val () = section "capture priority"
    val () = findIs "optional before a bounded group" ".b?(b{1,2})" "cbb" "(0,3)(2,1)"
    val () = findIs "greedy group keeps its characters" "(a*)(ab)*(b*)" "aabb" "(0,4)(0,2)-(2,2)"
    val () = findIs "star group with an empty body" "(a*)*" "b" "(0,0)(0,0)"
    val () = findIs "unused alternative" "(a)|(b)" "b" "(0,1)-(0,1)"

    (* ==== 16. Escapes ==== *)
    val () = section "escapes"
    val () = fullIs "\\n is a newline" "a\\nb" "a\nb" "true"
    val () = fullIs "\\n is not the letter n" "a\\nb" "anb" "false"
    val () = fullIs "control escapes" "\\t\\r\\f\\v\\a\\e\\0" "\t\r\f\v\a\027\000" "true"
    val () = fullIs "hex escapes" "\\x41\\x7e\\xfF" "A~\255" "true"
    val () = fullIs "octal after \\0" "\\012\\0608" "\n08" "true"
    val () = fullIs "escaped punctuation" "\\.\\*\\\\\\-\\/" ".*\\-/" "true"
    val () = rejects "\\1" "(a)\\1" "backreferences are not supported"
    val () = rejects "\\k<n>" "(?<n>a)\\k<n>" "backreferences are not supported"
    val () = rejects "\\Z" "a\\Z" "unknown escape \\Z"
    val () = fullIs "letters without a meaning in Perl stand for themselves"
               "\\i\\j\\m\\q\\y\\I\\J\\M\\O\\T\\Y[\\q]" "ijmqyIJMOTYq" "true"
    val () = fullIs "\\_ \\- \\@ \\: \\< \\\"" "\\_\\-\\@\\:\\<\\\"[\\_\\-]" "_-@:<\"_" "true"
    val () = rejects "\\x4" "\\x4" "\\x needs two hex digits"
    val () = rejects "\\x4g" "\\x4g" "\\x needs two hex digits"
    val () = rejects "trailing backslash" "a\\" "trailing backslash"

    (* ==== 17. Bracket classes ==== *)
    val () = section "bracket classes"
    val () = fullIs "[\\d]" "[\\d]" "5" "true"
    val () = fullIs "[\\d] has no backslash" "[\\d]" "\\" "false"
    val () = fullIs "[\\w.-]+" "[\\w.-]+" "a_1.b-c" "true"
    val () = fullIs "[^\\s,]+ rejects a space" "[^\\s,]+" "a b" "false"
    val () = fullIs "[\\]]" "[\\]]" "]" "true"
    val () = fullIs "leading ] is a member" "[]a]+" "]a" "true"
    val () = fullIs "leading ] after ^" "[^]a]" "]" "false"
    val () = fullIs "escaped range ends" "[\\x61-\\x63]+" "abc" "true"
    val () = fullIs "[\\n\\t\\\\\\b]+" "[\\n\\t\\\\\\b]+" "\n\t\\\b" "true"
    val () = fullIs "- at either end" "[-a]+[a-]+" "-aa-" "true"
    val () = fullIs "- next to a shorthand" "[\\d-x]+" "1-x" "true"
    val () = fullIs "one-character range" "[a-a]" "a" "true"
    val () = rejects "[z-a]" "[z-a]" "reversed range in character class"
    val () = rejects "[]" "[]" "unterminated character class"
    val () = rejects "[a\\]" "[a\\]" "unterminated character class"

    (* ==== 18. Flag scope ==== *)
    val () = section "scoped flags"
    val () = fullIs "flag starts where it is written" "a(?i)b" "Ab" "false"
    val () = fullIs "flag applies to the rest" "a(?i)b" "aB" "true"
    val () = fullIs "later flags merge" "(?i)a(?s)." "A\n" "true"
    val () = fullIs "leading (?-i) is off" "(?-i)abc" "ABC" "false"
    val () = fullIs "(?-i) turns it off again" "(?i)a(?-i)b" "AB" "false"
    val () = fullIs "(?i:...)" "(?i:abc)" "ABC" "true"
    val () = fullIs "(?i:...) ends at )" "(?i:a)b" "AB" "false"
    val () = fullIs "flag ends with its group" "((?i)a)b" "AB" "false"
    val () = fullIs "flag reaches later alternatives" "(?i)a|b" "B" "true"
    val () = fullIs "(?s-i:...)" "(?i)a(?s-i:.b)" "A\nb" "true"
    val () = fullIs "(?s-i:...) is case-sensitive" "(?i)a(?s-i:.b)" "A\nB" "false"
    val () = findIs "(?m) only after the flag" "^a$(?m)" "b\na" "none"
    val () = findIs "(?m)$ before a newline" "(?m)a$" "a\nb" "(0,1)"
    val () = rejects "unknown flag" "(?q)a" "unknown flag q"
    val () = fullIs "nothing after -" "(?i-)a(?-)b(?s-:.)" "AB\n" "true"

    (* ==== 19. Named groups ==== *)
    val () = section "named groups"
    val () = checkInt "(?P<y>...) at offset 0" (1, R.nGroups (R.compile "(?P<y>a)"))
    val () = check "(?P<y>...) name" (R.groupName (R.compile "(?P<y>a)") "y" = SOME 1)
    val () = check "name with digits and _"
               (R.groupName (R.compile "(?<_a1>a)") "_a1" = SOME 1)
    val () = rejects "empty name" "(?<>a)" "empty group name"
    val () = check "name with punctuation"
               (R.groupName (R.compile "(?<first-name>a)") "first-name" = SOME 1)
    val () = checkString "${name} with punctuation or a leading digit"
               ("b.a", R.replaceStr (R.compile "(?<x-y>a)(?<2nd>b)") "${2nd}.${x-y}" "ab")
    val twice = R.compile "(?<n>a)|(?<n>b)"
    val () = checkInt "a name used twice keeps both groups" (2, R.nGroups twice)
    val () = check "groupName gives the first of them" (R.groupName twice "n" = SOME 1)
    val () = checkString "${n} is the group that took part"
               ("[a][b]", R.replaceStr twice "[${n}]" "ab")
    val () = List.app
               (fn pat => rejects pat pat "lookaround is not supported")
               ["(?=a)", "(?!a)", "(?<=a>b)", "(?<!a>b)"]

    (* ==== 20. (?i) and negated classes ==== *)
    val () = section "(?i) with negated classes"
    val () = fullIs "(?i)[^a] rejects a" "(?i)[^a]" "a" "false"
    val () = fullIs "(?i)[^a] rejects A" "(?i)[^a]" "A" "false"
    val () = fullIs "(?i)[^a] accepts b" "(?i)[^a]" "b" "true"
    val () = findIs "(?i)[^a-z]+ skips letters" "(?i)[^a-z]+" "aBc1" "(3,1)"

    (* ==== 21. Lazy counted repeats ==== *)
    val () = section "lazy counted repeats"
    val () = fullIs "a{2}? is not optional" "a{2}?" "" "false"
    val () = fullIs "a{2}? matches two" "a{2}?" "aa" "true"
    val () = findIs "a{2,3}?" "a{2,3}?" "aaa" "(0,2)"
    val () = findIs "a{1,}?" "a{1,}?" "aaa" "(0,1)"
    val () = findIs "a{0,}?b" "a{0,}?b" "aab" "(0,3)"
    val () = findIs "fewest copies first" "(?:a|ab){0,2}?(?:c|a|$)" "aba" "(0,1)"
    val () = findIs "greedy forms unchanged" "a{2,3}" "aaaa" "(0,3)"
    val () = findIs "greedy a{2,}" "a{2,}" "aaaa" "(0,4)"
    val () = fullIs "brace that is no quantifier" "a{x}" "a{x}" "true"

    (* ==== 22. Replacement templates ==== *)
    val () = section "replacement templates"
    fun rep pat tmpl s = R.replaceStr (R.compile pat) tmpl s
    val ten = "(a)(b)(c)(d)(e)(f)(g)(h)(i)(j)"
    val () = checkString "$ before a letter is literal" ("$USD", rep "a" "$USD" "a")
    val () = checkString "$: is literal" ("$:", rep ten "$:" "abcdefghij")
    val () = checkString "${1x} names no group" ("[]", rep "(a)" "[${1x}]" "a")
    val () = checkString "unterminated ${ is literal" ("${1", rep "(a)" "${1" "a")
    val () = checkString "$10 with ten groups" ("j", rep ten "$10" "abcdefghij")
    val () = checkString "$10 with one group" ("a0", rep "(a)" "$10" "a")
    val () = checkString "${10} with one group" ("", rep "(a)" "${10}" "a")
    val () = checkString "$0, $$ and a final $" ("ab$ab$", rep "ab" "$0$$${0}$" "ab")
    val () = checkString "missing group" ("0-", rep "(a)" "0$2-" "a")

    (* ==== 23. Repeat limits ==== *)
    val () = section "repeat limits"
    val as1000 = String.implode (List.tabulate (1000, fn _ => #"a"))
    val () = fullIs "a{1000} accepted" "a{1000}" as1000 "true"
    val () = fullIs "a{0,1000} accepted" "a{0,1000}" as1000 "true"
    val as5000 = String.concat (List.tabulate (5, fn _ => as1000))
    val () = List.app (fn pat => fullIs pat pat as5000 "true")
               ["a{5000}", "a{1001,}", "a{0,20000}", "(?:a{1000}){5}", "a{0,20000}?"]
    val () = fullIs "a{5001}" "a{5001}" as5000 "false"
    val () = List.app
               (fn pat => rejects pat pat "pattern too large")
               ["a{500000}", "a{500001,}", "a{0,2147483647}", "a{2147483648}",
                "a{99999999999999999999}"]
    val () = rejects "nested counts" "((a{1000}){1000}){1000}" "pattern too large"
    val () = rejects "nested counts of nothing" "(?:(?:(?:){1000}){1000}){1000}" "pattern too large"
    fun nested 0 = "a" | nested k = "(" ^ nested (k - 1) ^ ")+"
    val () = fullIs "nested plus" (nested 24) "aaa" "true"
  in
    Harness.run ()
  end
end
