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
  in
    Harness.run ()
  end
end
