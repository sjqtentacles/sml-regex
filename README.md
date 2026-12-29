# sml-regex

[![CI](https://github.com/sjqtentacles/sml-regex/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-regex/actions/workflows/ci.yml)

A regular-expression engine for Standard ML built on **Thompson NFAs** and the
**Pike virtual machine** (Russ Cox). Matching runs in time linear in the
product of input length and pattern size — no catastrophic backtracking ReDoS.

## Compared to sml-rederiv

| | **sml-regex** (this library) | **sml-rederiv** |
|---|---|---|
| Engine | Thompson NFA → Pike VM | Brzozowski derivatives |
| Captures | Numbered + named groups | None (grouping only) |
| Alternation | Perl-style ordered (first wins) | POSIX leftmost-**longest** |
| Quantifiers | Greedy + lazy (`*?`, `+?`, `??`) | Greedy only |
| Anchors / flags | `^` `$` `\A` `\z` `\b` `\B`, `(?i)` `(?m)` `(?s)` | Basic syntax only |
| Search | `find` / `findAll` with capture spans | Leftmost-longest, no groups |
| Replace | `$1`, `${name}` capture expansion | Function receives matched text only |

Both libraries stay **linear-time** for a fixed pattern, including pathological
inputs like `a*a*a*...a*b`.

## Supported syntax (`compile` / `matchStr`)

```
literals            a b c ...
.                   any single character (respects (?s) dotall)
*  +  ?  *?  +?  ?? greedy / lazy quantifiers
{m} {m,} {m,n}      bounded repetition, lazy with a trailing ?
|                   ordered alternation
( )                 capturing group
(?: )               non-capturing group
(?<name> ) (?P<name> )  named capture
[abc] [a-z] [^...]  character classes; \d \w \s and escapes work inside
\d \D \w \W \s \S  shorthand classes
^ $ \A \z \b \B    anchors
(?i) (?m) (?s)     flags until the end of the enclosing group; (?s-i) clears i
(?i: )             flags for one non-capturing group
\n \t \r \f \v \a \e \0 \xHH   control characters and hex codes
\\c                 escape a metacharacter
```

A backslash before any other letter or digit raises `Syntax`, except before the
letters `i j m q y I J M O T Y`, which have no such meaning in Perl and stand for
themselves. A pattern that compiles to more than 500000 instructions (about two
per literal character, times any repeat count) also raises `Syntax`.

A group name may be used more than once, as in `(?<n>a)|(?<n>b)`: `groupName`
returns the first such group and `${n}` inserts the first one that took part.

In `replaceStr` templates, `$n`, `${n}` and `${name}` insert a group (empty if it
does not exist), `$$` is a dollar sign, and any other `$` is literal. `$10` is
group 10 if the pattern has one, otherwise group 1 followed by `0`.

## Out of scope

The Pike VM deliberately does **not** implement features that require
backtracking:

- **Backreferences** (`\1`, `\k<name>`)
- **Lookbehind / lookahead** assertions that need arbitrary backtracking

Use a backtracking engine if you need those features.

## Known limitations

- **Loops over empty matches**: when a repeated group can match the empty
  string, as in `(a*)*` or `(?:a||b)*`, an iteration that matches nothing is
  not entered once an earlier one has consumed input. The span of the match or
  of the group can then differ from Perl's. RE2 has the same difference.

- **`replaceStr` multi-character group expansion**: `expandRep` accumulated
  substituted group text in the same reverse-then-final-`List.rev` buffer
  used for literal characters, but spliced each group's text in as a
  forward-order block instead of a reversed one — so any `$n` / `${name}`
  substitution longer than one character (and not a palindrome) came out
  reversed (e.g. `${year}` for `"2024"` rendered as `"4202"`). Existing tests
  didn't catch this because every multi-character capture they exercised
  happened to be a palindrome (`"bbb"`, `"aa"`). This is **fixed**.

## API sketch

```sml
val re = Regex.compile "(?<word>\\w+)"

Regex.matches re "hello"                    (* whole-string match *)
Regex.find re "say hello there"             (* SOME {start, len, groups} *)
Regex.findAll re "a1 b22"                   (* non-overlapping matches *)
Regex.replaceStr re "$1!" "x y"             (* capture expansion in replacement *)
Regex.split (Regex.compile ",") "a,b,c"     (* ["a","b","c"] *)
```

`matches` is anchored to the **entire** input string. `find` / `findAll` scan
for the leftmost Perl-style match at each position.

## Example

`make example` builds and runs [`examples/demo.sml`](examples/demo.sml), which
compiles a date pattern with named capture groups, matches and searches with
it, reformats matches with `${name}` template expansion, and splits a string
(output is byte-identical under MLton and Poly/ML):

```
Pike-VM regex engine (sml-regex)

  matchStr "[a-z]+" "hello"      = true
  matches "2024-03-15"           = true
  matches "2024-03-15 "          = false

Pattern: (?<year>\d{4})-(?<month>\d{2})-(?<day>\d{2})
  nGroups                        = 3
  groupName "month"              = 2
  find: start=11 len=10 -> "2024-03-15"
  findAll count                  = 2

  replaceStr "${month}/${day}/${year}" -> Meeting on 03/15/2024 and again on 12/01/2024.
  split ",\\s*"                  = [red|green|blue|orange]
```

## Portability

Pure Standard ML (Basis library only). Verified on **MLton** and **Poly/ML**,
with **byte-identical** test output across both.

The default `int` is 32-bit on MLton and 63-bit on Poly/ML, so numbers in
patterns and templates are bounded before they can overflow: an oversized
`${n}` is a nonexistent group and expands to nothing, and an oversized repeat
count raises `Syntax`.

## Building and testing

```sh
make test        # MLton
make test-poly   # Poly/ML
make all-tests   # both
make clean
```

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-regex
smlpkg sync
```

Reference from your `.mlb`:

```
lib/github.com/sjqtentacles/sml-regex/regex.mlb
```

## Project layout

```
sml.pkg
Makefile
lib/github.com/sjqtentacles/sml-regex/
  regex.sig          REGEX signature
  ast.sml            internal AST
  parse.sml          surface-syntax parser
  nfa.sml            Thompson NFA compiler
  pikevm.sml         Pike virtual machine
  regex.sml          public facade
  regex.mlb
test/
  test.sml           assertion suite (23 sections)
.github/workflows/ci.yml
```

## License

MIT. See [LICENSE](LICENSE).
