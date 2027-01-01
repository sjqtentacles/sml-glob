(* Test suite for the Glob structure, standardized on the shared
 * sml-test Harness. *)

structure Tests =
struct
  open Harness

  structure G = Glob

  (* m pat s = does pat match s *)
  val m = G.matchString

  fun run () =
    let
    (* ---- literals ---- *)
    val () = check "literal exact" (m "abc" "abc")
    val () = check "literal no match" (not (m "abc" "abd"))
    val () = check "literal anchored (no suffix)" (not (m "abc" "abcd"))
    val () = check "literal anchored (no prefix)" (not (m "abc" "xabc"))
    val () = check "empty matches empty" (m "" "")
    val () = check "empty no match nonempty" (not (m "" "a"))

    (* ---- ? ---- *)
    val () = check "? one char" (m "a?c" "abc")
    val () = check "? any one char" (m "a?c" "axc")
    val () = check "? requires a char" (not (m "a?c" "ac"))
    val () = check "? not two chars" (not (m "a?c" "axxc"))
    val () = check "??? three" (m "???" "xyz")

    (* ---- * ---- *)
    val () = check "* matches all" (m "*" "anything at all")
    val () = check "* matches empty" (m "*" "")
    val () = check "prefix*" (m "abc*" "abcdef")
    val () = check "prefix* matches exact" (m "abc*" "abc")
    val () = check "*suffix" (m "*.sml" "foo.sml")
    val () = check "*suffix no match" (not (m "*.sml" "foo.txt"))
    val () = check "*mid*" (m "*test*" "my test case")
    val () = check "a*b*c" (m "a*b*c" "axxbyyc")
    val () = check "a*b*c no final c" (not (m "a*b*c" "axxbyy"))

    (* ---- pathological * runs (collapse / backtracking) ---- *)
    val () = check "many stars match" (m "a*a*a*b" "aaaaab")
    val () = check "many stars no match" (not (m "a*a*a*b" "aaaaa"))
    val () = check "**** collapses" (m "a****b" "aXYZb")
    val () = check "star-heavy long input"
                   (m "*a*a*a*a*a*" "xxaxxaxxaxxaxxaxx")

    (* ---- character classes ---- *)
    val () = check "class member" (m "[abc]" "b")
    val () = check "class non-member" (not (m "[abc]" "d"))
    val () = check "class in context" (m "f[aeiou]o" "foo")
    val () = check "range a-z" (m "[a-z]" "m")
    val () = check "range a-z reject" (not (m "[a-z]" "M"))
    val () = check "range 0-9" (m "file[0-9].txt" "file7.txt")
    val () = check "range 0-9 reject" (not (m "file[0-9].txt" "fileX.txt"))
    val () = check "multi-range [a-zA-Z]" (m "[a-zA-Z]" "Q")

    (* ---- negated classes ---- *)
    val () = check "negated [!abc] match" (m "[!abc]" "d")
    val () = check "negated [!abc] reject" (not (m "[!abc]" "a"))
    val () = check "negated [^abc] match" (m "[^abc]" "z")
    val () = check "negated range [!0-9]" (m "[!0-9]" "a")
    val () = check "negated range [!0-9] reject" (not (m "[!0-9]" "5"))

    (* ---- escapes ---- *)
    val () = check "escaped star literal" (m "a\\*b" "a*b")
    val () = check "escaped star not wildcard" (not (m "a\\*b" "axxb"))
    val () = check "escaped question literal" (m "a\\?b" "a?b")
    val () = check "escaped bracket literal" (m "\\[x\\]" "[x]")
    val () = check "escaped backslash" (m "a\\\\b" "a\\b")

    (* ---- combined ---- *)
    val () = check "complex pattern"
                   (m "src/*.[ch]" "src/main.c")
    val () = check "complex pattern h" (m "src/*.[ch]" "src/util.h")
    val () = check "complex pattern reject" (not (m "src/*.[ch]" "src/main.cpp"))
    val () = check "leading and trailing star" (m "*foo*" "afoob")

    (* ---- case-insensitive ---- *)
    val ci = G.caseInsensitive "Hello*World"
    val () = check "ci match exact case" (G.matches ci "Hello, World")
    val () = check "ci match different case" (G.matches ci "HELLO, WORLD")
    val () = check "ci match lower" (G.matches ci "hello, world")
    val () = check "ci class case-insensitive"
                   (G.matches (G.caseInsensitive "[a-z]") "M")
    val () = check "case-sensitive rejects different case" (not (m "abc" "ABC"))

    (* ---- a consistency batch ---- *)
    val cases =
        [ ("*.txt",      "readme.txt", true)
        , ("*.txt",      "readme.md",  false)
        , ("data_???",   "data_001",   true)
        , ("data_???",   "data_1",     false)
        , ("[A-Z]*",     "Hello",      true)
        , ("[A-Z]*",     "hello",      false)
        , ("a?c*z",      "abcxyz",     true)
        , ("",           "",           true)
        ]
    val allOk = List.all (fn (p, s, e) => m p s = e) cases
    val () = check "all consistency cases" allOk

    (* ---- strict compile / validate ---- *)
    val () = section "compileOpt / validate"
    val () = check "compileOpt ok" (Option.isSome (G.compileOpt "a*b[cd]"))
    val () = check "compileOpt rejects unterminated class" (not (Option.isSome (G.compileOpt "a[bc")))
    val () = check "validate clean -> NONE" (G.validate "a*b" = NONE)
    val () = check "validate flags unterminated" (Option.isSome (G.validate "[abc"))
    val () = check "validate escaped bracket ok" (G.validate "\\[abc" = NONE)

    (* ---- filter / partition ---- *)
    val () = section "filter / partition"
    val files = ["a.sml","b.txt","c.sml","d.md"]
    val () = checkStringList "filter *.sml" (["a.sml","c.sml"], G.filter (G.compile "*.sml") files)
    val (yes, no) = G.partition (G.compile "*.sml") files
    val () = checkStringList "partition matching" (["a.sml","c.sml"], yes)
    val () = checkStringList "partition rest" (["b.txt","d.md"], no)

    (* ---- brace expansion ---- *)
    val () = section "expand / compileBrace"
    val () = checkStringList "expand simple" (["ac","bc"], G.expand "{a,b}c")
    val () = checkStringList "expand product" (["ax","ay","bx","by"], G.expand "{a,b}{x,y}")
    val () = checkStringList "expand nested" (["a1","a2","b"], G.expand "{a{1,2},b}")
    val () = checkStringList "expand no braces" (["plain"], G.expand "plain")
    val () = checkStringList "expand suffix" (["foo.c","foo.h"], G.expand "foo.{c,h}")
    val () = check "compileBrace count" (List.length (G.compileBrace "{a,b,c}") = 3)
    val () = check "compileBrace matches"
               (List.exists (fn p => G.matches p "b.sml") (G.compileBrace "{a,b}.sml"))

    (* ---- path-aware matching ---- *)
    val () = section "matchPath (** and separator-aware *)"
    val () = check "* does not cross /" (not (G.matchPath "src/*.sml" "src/sub/x.sml"))
    val () = check "* matches within segment" (G.matchPath "src/*.sml" "src/x.sml")
    val () = check "** crosses /" (G.matchPath "src/**/*.sml" "src/a/b/x.sml")
    val () = check "** zero segments" (G.matchPath "src/**/x.sml" "src/x.sml")
    val () = check "** matches everything" (G.matchPath "**" "a/b/c")
    val () = check "? does not cross /" (not (G.matchPath "a?b" "a/b"))
    val () = check "literal path" (G.matchPath "a/b/c" "a/b/c")
    val () = check "path no match" (not (G.matchPath "a/b" "a/c"))

    (* ---- introspection ---- *)
    val () = section "isLiteral / literalPrefix / toRegexString"
    val () = check "isLiteral true" (G.isLiteral (G.compile "abc"))
    val () = check "isLiteral false for *" (not (G.isLiteral (G.compile "ab*")))
    val () = check "isLiteral escaped is literal" (G.isLiteral (G.compile "a\\*b"))
    val () = checkString "literalPrefix before *" ("src/", G.literalPrefix (G.compile "src/*.sml"))
    val () = checkString "literalPrefix full when literal" ("abc", G.literalPrefix (G.compile "abc"))
    val () = checkString "literalPrefix empty when wildcard first" ("", G.literalPrefix (G.compile "*.sml"))
    val () = checkString "toRegexString star" ("^a.*b$", G.toRegexString (G.compile "a*b"))
    val () = checkString "toRegexString question" ("^a.c$", G.toRegexString (G.compile "a?c"))
    val () = checkString "toRegexString escapes dot" ("^foo\\.sml$", G.toRegexString (G.compile "foo.sml"))
    val () = checkString "toRegexString class" ("^[abc]$", G.toRegexString (G.compile "[abc]"))
    val () = checkString "toRegexString negated class" ("^[^0-9]$", G.toRegexString (G.compile "[!0-9]"))

    (* ---- "**/" is whole segments ---- *)
    val () = section "**/ respects segment boundaries"
    fun no name b = check name (not b)
    val () = no "**/foo rejects xfoo" (G.matchPath "**/foo" "xfoo")
    val () = check "**/foo matches foo" (G.matchPath "**/foo" "foo")
    val () = check "**/foo matches x/y/foo" (G.matchPath "**/foo" "x/y/foo")
    val () = no "**/foo rejects x/yfoo" (G.matchPath "**/foo" "x/yfoo")
    val () = no "a/**/b rejects a/xb" (G.matchPath "a/**/b" "a/xb")
    val () = check "a/**/b matches a/b" (G.matchPath "a/**/b" "a/b")
    val () = check "a/**/b matches a/x/y/b" (G.matchPath "a/**/b" "a/x/y/b")
    val () = no "a/**/b rejects a/x/yb" (G.matchPath "a/**/b" "a/x/yb")
    val () = check "**/**/a matches a" (G.matchPath "**/**/a" "a")
    val () = no "****/foo rejects xfoo" (G.matchPath "****/foo" "xfoo")
    val () = check "****/foo matches foo" (G.matchPath "****/foo" "foo")
    val () = no "x**/b keeps its slash" (G.matchPath "x**/b" "xb")
    val () = check "x**/b matches x/y/b" (G.matchPath "x**/b" "x/y/b")
    val () = check "a**b still crosses /" (G.matchPath "a**b" "a/x/b")
    val () = check "a/** matches below a" (G.matchPath "a/**" "a/b/c")

    (* ---- ']' and '\\' inside a class ---- *)
    val () = section "] and backslash inside a class"
    val () = check "[]] matches ]" (m "[]]" "]")
    val () = no "[]] rejects [" (m "[]]" "[")
    val () = check "[!]] matches a" (m "[!]]" "a")
    val () = no "[!]] rejects ]" (m "[!]]" "]")
    val () = check "[]a] matches ]" (m "[]a]" "]")
    val () = check "[]a] matches a" (m "[]a]" "a")
    val () = check "matchPath []] matches ]" (G.matchPath "[]]" "]")
    val () = check "[\\]] matches ]" (m "[\\]]" "]")
    val () = check "matchPath [\\]] matches ]" (G.matchPath "[\\]]" "]")
    val () = check "[a\\]b] matches b" (m "[a\\]b]" "b")
    val () = check "[\\\\] matches backslash" (m "[\\\\]" "\\")
    val () = check "[a\\-z] matches -" (m "[a\\-z]" "-")
    val () = no "[a\\-z] is not a range" (m "[a\\-z]" "m")
    val () = check "[Z-\\]] is a range up to ]" (m "[Z-\\]]" "[")
    val () = check "[\\] is unterminated to validate" (Option.isSome (G.validate "[\\]"))
    val () = no "[\\] is unterminated to compile too" (m "[\\]" "\\")
    val () = check "[\\] is a literal [ then ]" (m "[\\]" "[]")

    (* ---- case-insensitive ranges and introspection ---- *)
    val () = section "case-insensitive ranges / introspection"
    fun ci pat s = G.matches (G.caseInsensitive pat) s
    val () = check "ci [A-_] matches B" (ci "[A-_]" "B")
    val () = check "ci [A-_] matches b" (ci "[A-_]" "b")
    val () = check "ci [A-_] matches _" (ci "[A-_]" "_")
    val () = no "ci [0-Z] rejects [" (ci "[0-Z]" "[")
    val () = check "ci [0-Z] matches m" (ci "[0-Z]" "m")
    val () = no "ci [!a-z] rejects M" (ci "[!a-z]" "M")
    val () = checkString "ci literalPrefix stops at a letter"
               ("", G.literalPrefix (G.caseInsensitive "SRC/*"))
    val () = checkString "ci literalPrefix keeps caseless characters"
               ("01/", G.literalPrefix (G.caseInsensitive "01/a*"))
    val () = no "ci letters are not literal" (G.isLiteral (G.caseInsensitive "abc"))
    val () = check "ci digits are literal" (G.isLiteral (G.caseInsensitive "123"))
    val () = checkString "ci toRegexString letters"
               ("^[aA][bB]1\\.$", G.toRegexString (G.caseInsensitive "aB1."))
    val () = checkString "ci toRegexString class"
               ("^[a-zA-Z_xX]$", G.toRegexString (G.caseInsensitive "[a-z_x]"))
    val () = checkString "ci toRegexString mixed range"
               ("^[0-Za-z]$", G.toRegexString (G.caseInsensitive "[0-Z]"))
    (* ---- options, errors, quoting, brace expansion: test_more.sml ---- *)
    val () = MoreTests.run ()
  in
    Harness.run ()
  end
end
