(* demo.sml - shell-style glob compilation and matching: wildcards, classes,
   case-insensitive matching, brace expansion, path-aware "**", and
   introspection. Deterministic: identical output on every run and both
   compilers. *)

structure G = Glob

val () = print "Glob demo\n"

val p = G.compile "*.txt"
val () = print ("matches \"notes.txt\" = " ^ Bool.toString (G.matches p "notes.txt") ^ "\n")
val () = print ("matches \"notes.md\"  = " ^ Bool.toString (G.matches p "notes.md") ^ "\n")

val () = print ("matchString \"[Hh]ello\" \"Hello\" = "
                ^ Bool.toString (G.matchString "[Hh]ello" "Hello") ^ "\n")

val ci = G.caseInsensitive "*.TXT"
val () = print ("caseInsensitive *.TXT matches \"a.txt\" = " ^ Bool.toString (G.matches ci "a.txt") ^ "\n")

val files = ["a.txt", "b.md", "c.txt", "readme"]
val (matching, rest) = G.partition p files
val () = print ("partition *.txt over [" ^ String.concatWith "," files ^ "]\n")
val () = print ("  matching     = [" ^ String.concatWith "," matching ^ "]\n")
val () = print ("  non-matching = [" ^ String.concatWith "," rest ^ "]\n")

val () = print ("expand \"file{1,2,3}.txt\" = ["
                ^ String.concatWith "," (G.expand "file{1,2,3}.txt") ^ "]\n")
val () = print ("compileBrace \"a{x,y}b\" pattern count = "
                ^ Int.toString (List.length (G.compileBrace "a{x,y}b")) ^ "\n")

val () = print ("matchPath \"src/**/*.sml\" \"src/lib/a.sml\" = "
                ^ Bool.toString (G.matchPath "src/**/*.sml" "src/lib/a.sml") ^ "\n")
val () = print ("matchPath \"src/*.sml\"    \"src/lib/a.sml\" = "
                ^ Bool.toString (G.matchPath "src/*.sml" "src/lib/a.sml") ^ "\n")

val () = print ("literalPrefix \"foo/bar*.txt\" = " ^ G.literalPrefix (G.compile "foo/bar*.txt") ^ "\n")
val () = print ("isLiteral \"plain.txt\"        = " ^ Bool.toString (G.isLiteral (G.compile "plain.txt")) ^ "\n")
val () = print ("toRegexString \"a?c\"          = " ^ G.toRegexString (G.compile "a?c") ^ "\n")

val () = print ("compileOpt \"[abc\" (unterminated class) = "
                ^ (case G.compileOpt "[abc" of NONE => "NONE" | SOME _ => "SOME") ^ "\n")
val () = print ("validate \"[abc\"                          = "
                ^ (case G.validate "[abc" of NONE => "ok" | SOME msg => "Err " ^ msg) ^ "\n")

(* ---- options, linear-time matching, errors, quoting, brace sequences ---- *)

fun showList xs = "[" ^ String.concatWith "," xs ^ "]"

val () = print "\nOptions\n"
val tree = ["src/a.sml", "src/lib/b.sml", "src/.cache/c.sml", "doc/a.md", ".hidden.sml"]
val everySml = G.compilePath "**/*.sml"
val () = print ("filter (compilePath \"**/*.sml\") = " ^ showList (G.filter everySml tree) ^ "\n")
val visible = G.compileWith { pathname = true, period = true, nocase = false,
                              noescape = false, globstar = true, classes = false }
                            "**/*.sml"
val () = print ("same with period = true          = " ^ showList (G.filter visible tree) ^ "\n")
val version = G.compileWith { pathname = false, period = false, nocase = true,
                              noescape = false, globstar = false, classes = true }
                            "v[[:digit:]].[[:digit:]]-[[:alpha:]]*"
val () = print ("[[:digit:]] and nocase on \"V1.4-RC2\" = " ^ Bool.toString (G.matches version "V1.4-RC2") ^ "\n")
val () = print ("literalDir \"src/lib/a*.sml\"   = " ^ G.literalDir (G.compilePath "src/lib/a*.sml") ^ "\n")
val () = print ("toString                      = " ^ G.toString everySml ^ "\n")
val () = print ("toEreString \"**/*.sml\" (path) = " ^ G.toEreString everySml ^ "\n")
val () = print ("toEreString with period       = " ^ G.toEreString visible ^ "\n")

val () = print "\nLinear-time matching\n"
val stars = G.compile "a*a*a*a*a*a*a*a*b"
val subject = CharVector.tabulate (2000, fn _ => #"a")
val () = print ("matchesLinear \"a*a*a*a*a*a*a*a*b\" on 2000 a's = "
                ^ Bool.toString (G.matchesLinear stars subject) ^ "\n")
val () = print ("the same subject with a final b               = "
                ^ Bool.toString (G.matchesLinear stars (subject ^ "b")) ^ "\n")

val () = print "\nErrors and quoting\n"
fun showCheck s =
    print ("check \"" ^ String.toString s ^ "\" = "
           ^ (case G.check s of NONE => "ok" | SOME e => G.errorToString e) ^ "\n")
val () = List.app showCheck ["a*[b-d]", "ab[cd", "abc\\", "[z-a]"]
val odd = "what?[1]*.txt"
val () = print ("escape \"" ^ odd ^ "\" = " ^ G.escape odd ^ "\n")
val () = print ("matchString (escape s) s = " ^ Bool.toString (G.matchString (G.escape odd) odd) ^ "\n")

val () = print "\nShell-style brace expansion\n"
val () = print ("expandBraces \"img{08..10}.{png,jpg}\" = "
                ^ showList (G.expandBraces "img{08..10}.{png,jpg}") ^ "\n")
val () = print ("expandBraces \"{a..e..2}{1..-1}\"      = "
                ^ showList (G.expandBraces "{a..e..2}{1..-1}") ^ "\n")
val () = print ("expandBraces \"${HOME}/{x}/{a,b}\"     = "
                ^ showList (G.expandBraces "${HOME}/{x}/{a,b}") ^ "\n")
val () = print ("expand       \"${HOME}/{x}/{a,b}\"     = "
                ^ showList (G.expand "${HOME}/{x}/{a,b}") ^ "\n")
val thirty = String.concat (List.tabulate (30, fn _ => "{a,b}"))
val () = print ("expandBracesAtMost 1000 on thirty {a,b} groups = "
                ^ (case G.expandBracesAtMost 1000 thirty of
                       NONE => "NONE (2^30 strings)"
                     | SOME xs => Int.toString (List.length xs)) ^ "\n")
