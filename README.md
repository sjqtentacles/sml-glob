# sml-glob

[![CI](https://github.com/sjqtentacles/sml-glob/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-glob/actions/workflows/ci.yml)

Shell-style glob pattern matching for Standard ML.

`sml-glob` compiles a glob pattern once and matches it against whole strings
(matching is anchored, as with filename globbing). It is a pure backtracking
matcher with no regex dependency.

Patterns built with `compileWith` take an option record (`pathname`, `period`,
`nocase`, `noescape`, `globstar`, POSIX `classes`) and are matched by a second
engine whose running time is bounded by pattern size times subject size; see
[Options and linear-time matching](#options-and-linear-time-matching).

## Syntax

| Pattern | Matches |
| --- | --- |
| `*` | any run of characters, including empty |
| `?` | exactly one character |
| `[abc]` | one of the listed characters |
| `[a-z]` | one character in the range |
| `[!...]` / `[^...]` | one character *not* listed (negation) |
| `[]...]` / `[\]]` | a class containing `]` (first, or escaped) |
| `\c` | the literal character `c` (escape) |

With `compileWith` and the `classes` option, a class may also contain:

| Item | Matches |
| --- | --- |
| `[:alnum:]` `[:alpha:]` `[:blank:]` `[:cntrl:]` `[:digit:]` `[:graph:]` `[:lower:]` `[:print:]` `[:punct:]` `[:space:]` `[:upper:]` `[:xdigit:]` | the POSIX class, over ASCII |
| `[.x.]` / `[=x=]` | the single character `x` (may be a range endpoint) |

## Portability

Pure Standard ML using only the Basis library -- no FFI, no threads. Verified
on **MLton** and **Poly/ML**.

## Building and testing

```sh
make test        # build + run the suite under MLton (default)
make test-poly   # run the suite under Poly/ML
make all-tests   # run under both
make clean
```

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-glob
smlpkg sync
```

Then reference the library basis from your own `.mlb`:

```
lib/github.com/sjqtentacles/sml-glob/glob.mlb
```

For Poly/ML, `use` the `glob.sig` and `glob.sml` sources in order.

## Usage

```sml
val ok  = Glob.matchString "*.sml" "foo.sml"     (* true  *)
val no  = Glob.matchString "*.sml" "foo.txt"     (* false *)
val c   = Glob.matchString "src/*.[ch]" "src/main.c"  (* true *)

(* compile once, match many *)
val p = Glob.compile "data_???"
val a = Glob.matches p "data_001"                (* true  *)
val b = Glob.matches p "data_1"                  (* false *)

(* case-insensitive *)
val ci = Glob.caseInsensitive "Hello*World"
val d = Glob.matches ci "HELLO, WORLD"           (* true *)
```

Escapes make special characters literal:

```sml
Glob.matchString "a\\*b" "a*b"     (* true:  the * is literal  *)
Glob.matchString "a\\*b" "axxb"    (* false: not a wildcard    *)
```

### Filtering lists

```sml
val p = Glob.compile "*.sml"
val srcs = Glob.filter p ["a.sml","b.txt","c.sml"]      (* ["a.sml","c.sml"] *)
val (yes, no) = Glob.partition p ["a.sml","b.txt"]      (* (["a.sml"], ["b.txt"]) *)
```

### Brace expansion

`expand` produces every literal alternative (the cartesian product across
groups, with nesting); `compileBrace` compiles each one to a pattern.

```sml
Glob.expand "{a,b}c"         (* ["ac","bc"] *)
Glob.expand "{a,b}{x,y}"     (* ["ax","ay","bx","by"] *)
Glob.expand "foo.{c,h}"      (* ["foo.c","foo.h"] *)
val ps = Glob.compileBrace "{a,b}.sml"   (* two patterns *)
```

### Path-aware matching

`matchPath` treats `/` as a separator: a single `*`/`?` will not cross it, and
`**` (globstar) matches across separators, including zero segments.

```sml
Glob.matchPath "src/*.sml"    "src/x.sml"      (* true  *)
Glob.matchPath "src/*.sml"    "src/sub/x.sml"  (* false: * stops at /  *)
Glob.matchPath "src/**/*.sml" "src/a/b/x.sml"  (* true  *)
Glob.matchPath "src/**/x.sml" "src/x.sml"      (* true: ** matches zero dirs *)
Glob.matchPath "**/foo"       "xfoo"           (* false: **/ is whole segments *)
```

A `**` that is not a whole segment (`a**b`) matches any run of characters,
`/` included.

### Strict compilation & introspection

```sml
Glob.compileOpt "a[bc"          (* NONE: unterminated class *)
Glob.validate   "a[bc"          (* SOME "unterminated '[' character class" *)
Glob.isLiteral     (Glob.compile "abc")       (* true  *)
Glob.literalPrefix (Glob.compile "src/*.sml") (* "src/" — prune a dir walk *)
Glob.toRegexString (Glob.compile "a*b?.sml")  (* "^a.*b.\\.sml$" *)
```

In a `caseInsensitive` pattern a letter matches two characters, so it ends the
literal prefix, makes `isLiteral` false, and is rendered as `[aA]`.

### Options and linear-time matching

`compileWith` takes a record of six switches. `defaults` has them all off and
accepts the same language as `compile`; `pathOptions` is `pathname` plus
`globstar`, and `matches (compileWith pathOptions p) s` equals `matchPath p s`.

| Option | Effect |
| --- | --- |
| `pathname` | `/` in the subject is matched only by `/` in the pattern (`*`, `?`, classes stop at it) |
| `period` | a `.` at the start of the subject (with `pathname`: of a segment) needs a literal `.` that is first in the pattern or directly after a `/`; `*`, `?`, classes, `**` and `**/` do not match it, and `*.c` does not match `.c` |
| `nocase` | ASCII letters match in either case |
| `noescape` | backslash is an ordinary character |
| `globstar` | with `pathname`: `**/` at a segment start is zero or more whole segments, any other `**` crosses `/`; without it `**` is `*` |
| `classes` | `[:name:]`, `[.x.]`, `[=x=]` inside brackets |

```sml
val sml = Glob.compilePath "**/*.sml"          (* = compileWith pathOptions *)
Glob.filter sml ["src/a.sml", "src/.cache/c.sml", "doc/a.md"]
                                               (* ["src/a.sml","src/.cache/c.sml"] *)
val visible = Glob.compileWith
  { pathname = true, period = true, nocase = false,
    noescape = false, globstar = true, classes = false } "**/*.sml"
Glob.matches visible "src/.cache/c.sml"        (* false: .cache is hidden *)
Glob.matches visible "src/lib/b.sml"           (* true *)
Glob.matches visible "src/.sml"                (* false: the dot follows a star, not a slash *)

val v = Glob.compileWith
  { pathname = false, period = false, nocase = true,
    noescape = false, globstar = false, classes = true }
  "v[[:digit:]].[[:digit:]]-[[:alpha:]]*"
Glob.matches v "V1.4-RC2"                      (* true *)
```

`matches` on a pattern from `compile` or `caseInsensitive` backtracks: on a
subject that almost matches, its time grows like the subject length to the
power of the number of stars. `matchPath` has the same property. Two ways
around it:

```sml
(* any pattern, same answer as matches, time O(pattern * subject) *)
Glob.matchesLinear (Glob.compile "a*a*a*a*a*a*a*a*b") subject

(* or compile with compileWith: matches, filter and partition are then linear *)
Glob.matches (Glob.compileWith Glob.defaults "a*a*a*a*a*a*a*a*b") subject
Glob.matches (Glob.compilePath "**/a/**/a/**/b") path
```

Measured with MLton on a busy machine (one run, CPU time): `a*a*a*a*a*b`
against 200 `a`s took 7.6 s with `matches` and under 1 ms with `matchesLinear`
(19 ms against 100,000 `a`s); `**/a/**/a/**/a/**/b` against 400 `a/` segments
took 3.7 s with `matchPath` and under 1 ms compiled with `compilePath`. On
ordinary patterns the new engine is not faster: filtering 200,000 names with
`*.sml` took 146 ms with a `compile` pattern and 178 ms with a `compileWith`
pattern (Poly/ML: 85 ms and 131 ms).

`isLiteral`, `literalPrefix`, `toRegexString`, `filter` and `partition` accept
`compileWith` patterns. `literalDir` is the literal prefix cut back to its last
`/`, the directory a walk has to start from; `toString` returns the source
text; `optionsOf` the options.

```sml
Glob.literalDir (Glob.compilePath "src/lib/a*.sml")   (* "src/lib/" *)
Glob.toString   (Glob.compilePath "src/lib/a*.sml")   (* "src/lib/a*.sml" *)
```

`toEreString` prints an anchored POSIX extended regular expression (C locale)
for any pattern, with every option applied. It is spelled so that Perl-style
engines read it the same way: no backslash escapes inside brackets other than
a doubled backslash, `]` first, `-` last. Classes are printed from their
member set, so a one-member class becomes a literal and a class that can never
match (`[z-a]`) becomes `.^`. The string never contains a NUL byte, so it can
be passed to `regcomp`. The engine must let `.` match newline and must
not treat `^`/`$` as line anchors. For `compileWith` patterns `toRegexString`
returns the same string; for `compile` patterns it keeps its older spelling.

```sml
Glob.toEreString (Glob.compilePath "**/*.sml")   (* "^([^/]*/)*[^/]*\\.sml$" *)
Glob.toEreString visible     (* "^(([^./][^/]*)?/)*[^./][^/]*\\.sml$" *)
Glob.toEreString (Glob.compile "a[z-a]b")        (* "^a.^b$" *)
```

### Errors and quoting

`check` reports the first malformed construct and its byte offset. It is
stricter than `validate`/`compileOpt`, which still reject only an unterminated
class; the lenient compilers accept everything.

```sml
Glob.check "ab[cd"     (* SOME (UnterminatedClass 2) *)
Glob.check "abc\\"     (* SOME (TrailingBackslash 3) *)
Glob.check "[z-a]"     (* SOME (ReversedRange 1) *)
Glob.checkWith opts "[[:nope:]]"   (* SOME (BadClassName 1), with classes = true *)
Option.map Glob.errorToString (Glob.check "ab[cd")
                       (* SOME "unterminated '[' character class at offset 2" *)
```

`escape` backslash-quotes `* ? [ \ { }`, so that the result matches exactly
the original string under `compile` and `matchPath`, and `expand` leaves it
alone (it is no use with the `noescape` option, where a backslash quotes
nothing):

```sml
Glob.escape "what?[1]*.txt"                       (* "what\\?\\[1]\\*.txt" *)
Glob.matchString (Glob.escape s) s                (* true for every s *)
```

### Shell-style brace expansion

`expandBraces` follows the bash manual where `expand` does not: a group needs
a comma or a sequence (`{x}` and `{}` stay as they are), an unmatched `{` is an
ordinary character, `${...}` is copied unchanged, and sequences are expanded.

```sml
Glob.expandBraces "img{08..10}.{png,jpg}"
  (* ["img08.png","img08.jpg","img09.png","img09.jpg","img10.png","img10.jpg"] *)
Glob.expandBraces "{a..e..2}{1..-1}"   (* ["a1","a0","a-1","c1","c0","c-1","e1","e0","e-1"] *)
Glob.expandBraces "${HOME}/{x}/{a,b}"  (* ["${HOME}/{x}/a","${HOME}/{x}/b"] *)
Glob.expand       "${HOME}/{x}/{a,b}"  (* ["$HOME/x/a","$HOME/x/b"] *)
Glob.expandBraces "{a{b,c}"            (* ["{ab","{ac"] *)
```

Sequences are `{x..y}` or `{x..y..step}` over integers or single ASCII letters;
the sign of the step is ignored and 0 means 1. If either bound has a leading
zero, every term is padded to the wider bound's width (`{-01..1}` gives `-01`,
`000`, `001`). Bounds and steps are limited to nine significant digits, so the
same text is a sequence on every compiler; a longer number leaves the group
literal. A leading `+` is not accepted.

n two-way groups expand to 2^n strings. `expandBracesAtMost n s` counts first
and returns `NONE`, without building anything, when there would be more than
`n`:

```sml
Glob.expandBracesAtMost 4 "{a,b}{c,d}"   (* SOME ["ac","ad","bc","bd"] *)
Glob.expandBracesAtMost 3 "{a,b}{c,d}"   (* NONE *)
```

The limit counts strings, not bytes. Each string can be as long as the input
(a long suffix, or a bound with many leading zeros), so the result can hold up
to `n * size s` characters; for untrusted text limit `size s` as well.

Where the input is malformed, bash itself is the only reference. On 328,616
generated inputs in which every brace pair is a comma group or a sequence (or
is unpaired), `expandBraces` gave the same words as bash 3.2.57. It differs
where a pair is neither, as in `{a},b}`: this library leaves `{a}` alone and
returns the text unchanged, while that bash lets the `{` pair with the later
`}` and prints `a}` and `b`. Likewise `x{3..x}{,x}y` gives two words here
(`{3..x}` is literal, `{,x}` is a group) and is left unchanged by that bash.
Increments and zero padding are newer than bash
3.2 and were written from the manual, not compared with a running bash.

## API summary

| Function | Description |
| --- | --- |
| `compile : string -> pattern` | Compile a glob pattern (lenient). |
| `compileOpt : string -> pattern option` | Strict compile; `NONE` on malformed. |
| `validate : string -> string option` | `SOME msg` on malformed, else `NONE`. |
| `matches : pattern -> string -> bool` | Match a compiled pattern (anchored). |
| `matchString : string -> string -> bool` | Compile + match in one step. |
| `matchPath : string -> string -> bool` | Path-aware match (`/`-respecting, `**`). |
| `caseInsensitive : string -> pattern` | Compile a case-insensitive pattern. |
| `filter : pattern -> string list -> string list` | Keep matching strings. |
| `partition : pattern -> string list -> string list * string list` | Split by match. |
| `expand : string -> string list` | Brace expansion to literal alternatives. |
| `compileBrace : string -> pattern list` | Compile each brace expansion. |
| `literalPrefix : pattern -> string` | Leading literal run before first wildcard. |
| `isLiteral : pattern -> bool` | True if the pattern has no wildcards. |
| `toRegexString : pattern -> string` | Anchored regex equivalent. |
| `type options` | `{pathname, period, nocase, noescape, globstar, classes}`, all `bool`. |
| `defaults`, `pathOptions : options` | All off; `pathname` + `globstar`. |
| `compileWith : options -> string -> pattern` | Compile with options (lenient, linear-time matching). |
| `compilePath : string -> pattern` | `compileWith pathOptions`. |
| `optionsOf : pattern -> options` | The options of a pattern. |
| `matchesLinear : pattern -> string -> bool` | `matches`, in time O(pattern × subject) for every pattern. |
| `toString : pattern -> string` | The source text. |
| `literalDir : pattern -> string` | Literal prefix up to its last `/`. |
| `toEreString : pattern -> string` | Anchored POSIX ERE, all options applied. |
| `datatype error` | `UnterminatedClass`, `TrailingBackslash`, `ReversedRange`, `BadClassName`, each `of int` (byte offset). |
| `check : string -> error option` | First malformed construct, or `NONE`. |
| `checkWith : options -> string -> error option` | The same under options. |
| `errorOffset : error -> int` | The offset an error carries. |
| `errorToString : error -> string` | Message with the offset. |
| `escape : string -> string` | Backslash-quote `* ? [ \ { }`. |
| `expandBraces : string -> string list` | bash-style brace expansion with sequences. |
| `expandBracesAtMost : int -> string -> string list option` | The same, `NONE` above a count limit. |

## Example

`make example` builds and runs [`examples/demo.sml`](examples/demo.sml), which
compiles and matches globs, partitions a file list, expands brace patterns,
matches path-aware `**` patterns, inspects a compiled pattern, and then shows
the option record, linear-time matching, positioned errors, quoting and
shell-style brace expansion (output is byte-identical under MLton and Poly/ML):

```
Glob demo
matches "notes.txt" = true
matches "notes.md"  = false
matchString "[Hh]ello" "Hello" = true
caseInsensitive *.TXT matches "a.txt" = true
partition *.txt over [a.txt,b.md,c.txt,readme]
  matching     = [a.txt,c.txt]
  non-matching = [b.md,readme]
expand "file{1,2,3}.txt" = [file1.txt,file2.txt,file3.txt]
compileBrace "a{x,y}b" pattern count = 2
matchPath "src/**/*.sml" "src/lib/a.sml" = true
matchPath "src/*.sml"    "src/lib/a.sml" = false
literalPrefix "foo/bar*.txt" = foo/bar
isLiteral "plain.txt"        = true
toRegexString "a?c"          = ^a.c$
compileOpt "[abc" (unterminated class) = NONE
validate "[abc"                          = Err unterminated '[' character class

Options
filter (compilePath "**/*.sml") = [src/a.sml,src/lib/b.sml,src/.cache/c.sml,.hidden.sml]
same with period = true          = [src/a.sml,src/lib/b.sml]
[[:digit:]] and nocase on "V1.4-RC2" = true
literalDir "src/lib/a*.sml"   = src/lib/
toString                      = **/*.sml
toEreString "**/*.sml" (path) = ^([^/]*/)*[^/]*\.sml$
toEreString with period       = ^(([^./][^/]*)?/)*[^./][^/]*\.sml$

Linear-time matching
matchesLinear "a*a*a*a*a*a*a*a*b" on 2000 a's = false
the same subject with a final b               = true

Errors and quoting
check "a*[b-d]" = ok
check "ab[cd" = unterminated '[' character class at offset 2
check "abc\\" = trailing backslash at offset 3
check "[z-a]" = reversed range in character class at offset 1
escape "what?[1]*.txt" = what\?\[1]\*.txt
matchString (escape s) s = true

Shell-style brace expansion
expandBraces "img{08..10}.{png,jpg}" = [img08.png,img08.jpg,img09.png,img09.jpg,img10.png,img10.jpg]
expandBraces "{a..e..2}{1..-1}"      = [a1,a0,a-1,c1,c0,c-1,e1,e0,e-1]
expandBraces "${HOME}/{x}/{a,b}"     = [${HOME}/{x}/a,${HOME}/{x}/b]
expand       "${HOME}/{x}/{a,b}"     = [$HOME/x/a,$HOME/x/b]
expandBracesAtMost 1000 on thirty {a,b} groups = NONE (2^30 strings)
```

## License

MIT. See [LICENSE](LICENSE).
