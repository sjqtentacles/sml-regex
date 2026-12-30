(* regex.sig

   A regular-expression engine for Standard ML built on Thompson NFAs and the
   Pike virtual machine (Russ Cox). Matching runs in time linear in the
   product of input length and pattern size — no catastrophic backtracking.

   Compared to sml-rederiv (Brzozowski derivatives, POSIX leftmost-longest,
   no captures), sml-regex targets Perl-style surface syntax: capture groups,
   named groups, greedy/lazy quantifiers, anchors, inline flags, and
   ordered alternation. *)

signature REGEX =
sig
  type re

  exception Syntax of string

  (* Compile a textual pattern into an opaque `re`.
     Raises `Syntax` on malformed input.

     Supported surface syntax (non-exhaustive):
       literals, '.', '*', '+', '?', '*?', '+?', '??' (lazy quantifiers)
       '|', '( )' capturing groups, '(?: )' non-capturing groups
       '(?<name>...)' / '(?P<name>...)' named captures
       '[abc]', '[a-z]', '[^...]', '\\d', '\\w', '\\s', also inside brackets
       '\\n', '\\t', '\\r', '\\f', '\\v', '\\a', '\\e', '\\0', '\\xHH'; a backslash before
         any other letter or digit raises `Syntax`, except the letters
         'ijmqyIJMOTY', which stand for themselves
       '^', '$', '\\A', '\\z', '\\b', '\\B'
       flags 'i', 'm', 's': '(?i)' until the end of the enclosing group,
         '(?i:...)' for one group, '(?s-i)' to set and clear
       bounded quantifiers '{m}', '{m,}', '{m,n}' on the preceding atom, lazy
         with a '?' after them
       a pattern of more than 500000 instructions raises `Syntax`

     Intentionally out of scope: backreferences, lookbehind/lookahead that
     require backtracking. See README. *)
  val compile : string -> re

  (* Match the entire string (implicitly anchored at both ends). *)
  val matches : re -> string -> bool

  (* Convenience: compile then `matches`. *)
  val matchStr : string -> string -> bool

  type matchResult =
      { start : int
      , len : int
      , groups : (int * int) option vector
      }

  (* Leftmost Perl-style match anywhere in the string. `groups` index 0 is the
     overall match; index i is capture group i (1-based numbering in the
     pattern). NONE entries mark groups that did not participate. *)
  val find : re -> string -> matchResult option

  val findAll : re -> string -> matchResult list

  (* Replace the first match. The function receives the matched substring and
     the capture-group span vector (same layout as `find`). *)
  val replace
      : re -> (string * (int * int) option vector -> string) -> string -> string

  val replaceAll
      : re -> (string * (int * int) option vector -> string) -> string -> string

  (* Replace all matches with a template, expanding `$0`..`$n`, `${n}` and
     `${name}` (the first group of that name that took part); `$$` is a dollar sign and any other `$` is literal. `$10` is
     group 10 if the pattern has one, otherwise group 1 followed by "0". *)
  val replaceStr : re -> string -> string -> string

  (* Split on matches of `re`. Trailing empty segments are kept (Perl-like). *)
  val split : re -> string -> string list

  (* ---- optional introspection (stable enough for tests) ---- *)

  val nGroups : re -> int
  val groupName : re -> string -> int option
end
