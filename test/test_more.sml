(* Tests for the option-driven engine (compileWith and friends), positioned
 * errors, quoting and shell-style brace expansion, plus the corners of the
 * original API that the first suite does not reach.
 *
 * Several groups compare the library with a small independent model written
 * here (a dynamic-programming matcher, a direct fnmatch-style matcher, a
 * backtracking regular-expression matcher). A group that sweeps many cases
 * prints one line; on failure that line names the first failing case. *)

structure MoreTests =
struct
  open Harness

  structure G = Glob

  fun no name b = check name (not b)

  (* ---- case generators ---- *)

  (* every string over [alphabet] of length 0..maxLen, shortest first *)
  fun strings (alphabet, maxLen) =
      let
        val cs = String.explode alphabet
        fun grow level =
            List.concat (List.map (fn s => List.map (fn c => s ^ String.str c) cs) level)
        fun go (k, level, acc) =
            if k = maxLen then List.concat (List.rev (level :: acc))
            else go (k + 1, grow level, level :: acc)
      in go (0, [""], []) end

  (* a fixed linear congruential generator (Numerical Recipes constants) *)
  val seed = ref (0wx2545F491 : Word32.word)
  fun rand n =
      (seed := !seed * 0w1664525 + 0w1013904223;
       Word32.toInt (Word32.mod (Word32.>> (!seed, 0w8), Word32.fromInt n)))
  fun randString (alphabet, maxLen) =
      let val len = rand (maxLen + 1)
      in CharVector.tabulate
           (len, fn _ => String.sub (alphabet, rand (String.size alphabet)))
      end

  (* run [f] on every (p, s); report the first pair for which it is false *)
  fun sweep name (ps, ss) f =
      let
        fun find [] = NONE
          | find (p :: rest) =
              (case List.find (fn s => not (f (p, s))) ss of
                   SOME s => SOME (p, s)
                 | NONE => find rest)
        val total = Int.toString (List.length ps * List.length ss)
      in
        case find ps of
            NONE => check (name ^ " (" ^ total ^ " cases)") true
          | SOME (p, s) =>
              check (name ^ " (" ^ total ^ " cases): first failure pattern \""
                     ^ String.toString p ^ "\" subject \"" ^ String.toString s ^ "\"")
                    false
      end

  fun repeat (s, k) = String.concat (List.tabulate (k, fn _ => s))

  (* ---- model 1: dynamic programming over * ? and literals ---- *)

  fun dpMatch (p, s) =
      let
        val m = String.size p and n = String.size s
        val t = Array.array ((m + 1) * (n + 1), false)
        fun get (i, j) = Array.sub (t, i * (n + 1) + j)
        fun set (i, j, b) = Array.update (t, i * (n + 1) + j, b)
        val () = set (0, 0, true)
        fun row i =
            if i > m then ()
            else
              let
                val c = String.sub (p, i - 1)
                fun col j =
                    if j > n then ()
                    else
                      (set (i, j,
                            if c = #"*"
                            then get (i - 1, j) orelse (j > 0 andalso get (i, j - 1))
                            else j > 0 andalso get (i - 1, j - 1)
                                 andalso (c = #"?" orelse c = String.sub (s, j - 1)));
                       col (j + 1))
              in col 0; row (i + 1) end
      in row 1; get (m, n) end

  (* ---- model 2: fnmatch with FNM_PATHNAME / FNM_PERIOD / nocase, plus
     globstar, for patterns made of * ? and literals only, written directly
     from the rules (no tokens, plain recursion). POSIX 2.13.3: a leading
     period is matched only by a period that is the first character of the
     pattern or directly follows a slash. ---- *)

  fun fnModel { pathname, period, nocase, globstar } (p, s) =
      let
        val m = String.size p and n = String.size s
        fun lead j = j = 0 orelse (pathname andalso String.sub (s, j - 1) = #"/")
        (* may a wildcard take the subject character at j? *)
        fun free j =
            let val c = String.sub (s, j)
            in not (pathname andalso c = #"/")
               andalso not (period andalso c = #"." andalso lead j)
            end
        (* may the literal at i take the subject character at j? *)
        fun litOk (i, j) =
            not (period andalso String.sub (s, j) = #"." andalso lead j)
            orelse i = 0 orelse String.sub (p, i - 1) = #"/"
        fun stars i = if i < m andalso String.sub (p, i) = #"*"
                      then 1 + stars (i + 1) else 0
        fun eq (a, b) = a = b orelse (nocase andalso Char.toLower a = Char.toLower b)
        fun go (i, j) =
            if i = m then j = n
            else if globstar andalso stars i >= 2 then
              let
                val k = i + stars i
                val dirs = k < m andalso String.sub (p, k) = #"/"
                           andalso (k - i) mod 2 = 0
                           andalso (i = 0 orelse String.sub (p, i - 1) = #"/")
                fun hidden j = period andalso j < n andalso lead j
                               andalso String.sub (s, j) = #"."
                fun segEnd j = if j >= n then NONE
                               else if String.sub (s, j) = #"/" then SOME (j + 1)
                               else segEnd (j + 1)
                fun skipDirs j =
                    go (k + 1, j)
                    orelse (not (hidden j)
                            andalso (case segEnd j of
                                         NONE => false
                                       | SOME j' => skipDirs j'))
                fun run j = go (k, j)
                            orelse (j < n andalso not (hidden j) andalso run (j + 1))
              in if dirs then skipDirs j else run j end
            else
              case String.sub (p, i) of
                  #"*" => go (i + 1, j)
                          orelse (j < n andalso free j andalso go (i, j + 1))
                | #"?" => j < n andalso free j andalso go (i + 1, j + 1)
                | c => j < n andalso eq (c, String.sub (s, j)) andalso litOk (i, j)
                       andalso go (i + 1, j + 1)
      in go (0, 0) end

  (* ---- model 3: a backtracking matcher for the regular expressions the
     library prints: literals, \c, ., [...] and [^...], ( | ), postfix * and
     ?, ^ and $ as position tests ---- *)

  datatype re =
      RChar of char
    | RAny
    | RSet of bool * (char * char) list
    | RSeq of re list
    | RAlt of re list
    | RStar of re
    | ROpt of re
    | RBol
    | REol

  exception BadRegex of string

  fun parseRe r =
      let
        val n = String.size r
        fun at i = String.sub (r, i)
        fun bracket i =
            let
              val neg = i < n andalso at i = #"^"
              val i0 = if neg then i + 1 else i
              fun one j = if j >= n then raise BadRegex r
                          else if at j = #"\\" then (at (j + 1), j + 2)
                          else (at j, j + 1)
              fun items (j, acc) =
                  if j >= n then raise BadRegex r
                  else if at j = #"]" andalso j <> i0 then (RSet (neg, acc), j + 1)
                  else
                    let val (c, k) = one j in
                      if k + 1 < n andalso at k = #"-" andalso at (k + 1) <> #"]"
                      then let val (d, k2) = one (k + 1) in items (k2, (c, d) :: acc) end
                      else items (k, (c, c) :: acc)
                    end
            in items (i0, []) end
        fun postfix (a, i) =
            if i < n andalso at i = #"*" then postfix (RStar a, i + 1)
            else if i < n andalso at i = #"?" then postfix (ROpt a, i + 1)
            else (a, i)
        fun atom i =
            case at i of
                #"(" => let val (a, j) = alt (i + 1)
                        in if j < n andalso at j = #")" then (a, j + 1)
                           else raise BadRegex r
                        end
              | #"[" => bracket (i + 1)
              | #"." => (RAny, i + 1)
              | #"^" => (RBol, i + 1)
              | #"$" => (REol, i + 1)
              | #"\\" => (RChar (at (i + 1)), i + 2)
              | c => if Char.contains "*?+{}|)" c then raise BadRegex r
                     else (RChar c, i + 1)
        and seq (i, acc) =
            if i >= n orelse at i = #"|" orelse at i = #")"
            then (RSeq (List.rev acc), i)
            else let val (a, j) = postfix (atom i) in seq (j, a :: acc) end
        and alt i =
            let
              fun more (j, acc) =
                  let val (a, k) = seq (j, []) in
                    if k < n andalso at k = #"|" then more (k + 1, a :: acc)
                    else (RAlt (List.rev (a :: acc)), k)
                  end
            in more (i, []) end
        val (a, j) = alt 0
      in
        if j = n then a else raise BadRegex r
      end

  (* unanchored at the API level: the printed expressions carry ^ and $ *)
  fun reMatchTree (tree, s) =
      let
        val n = String.size s
        fun m (RChar c, i, k) = i < n andalso String.sub (s, i) = c andalso k (i + 1)
          | m (RAny, i, k) = i < n andalso k (i + 1)
          | m (RSet (neg, items), i, k) =
              i < n
              andalso (List.exists (fn (lo, hi) => lo <= String.sub (s, i)
                                                   andalso String.sub (s, i) <= hi)
                                   items <> neg)
              andalso k (i + 1)
          | m (RSeq [], i, k) = k i
          | m (RSeq (a :: rest), i, k) = m (a, i, fn j => m (RSeq rest, j, k))
          | m (RAlt alts, i, k) = List.exists (fn a => m (a, i, k)) alts
          | m (RStar a, i, k) =
              k i orelse m (a, i, fn j => j > i andalso m (RStar a, j, k))
          | m (ROpt a, i, k) = k i orelse m (a, i, k)
          | m (RBol, i, k) = i = 0 andalso k i
          | m (REol, i, k) = i = n andalso k i
      in m (tree, 0, fn i => i = n) end

  fun reMatch (r, s) = reMatchTree (parseRe r, s)

  (* a pattern agrees with its printed regular expression on all subjects *)
  fun regexAgrees render subjects pat =
      let val tree = parseRe (render pat)
      in List.all (fn s => G.matches pat s = reMatchTree (tree, s)) subjects end
      handle BadRegex _ => false

  fun opts (pathname, period, nocase, noescape, globstar, classes) : G.options =
      { pathname = pathname, period = period, nocase = nocase,
        noescape = noescape, globstar = globstar, classes = classes }

  val d = G.defaults
  fun mw (o' : G.options) p s = G.matches (G.compileWith o' p) s

  fun errStr NONE = "NONE"
    | errStr (SOME e) = G.errorToString e

  val intMaxRef = ref (valOf Int.maxInt)

  fun run () =
    let
    (* ================= corners of the original API ================= *)
    val m = G.matchString

    val () = section "original API: class corners"
    val () = check "[a-] has a literal -" (m "[a-]" "-")
    val () = check "[a-] has a" (m "[a-]" "a")
    val () = no "[a-] is not a range" (m "[a-]" "b")
    val () = check "[-a] has a literal -" (m "[-a]" "-")
    val () = check "[!-a] rejects -" (not (m "[!-a]" "-"))
    val () = check "[!-a] accepts b" (m "[!-a]" "b")
    val () = check "[^]] accepts a" (m "[^]]" "a")
    val () = check "[a-c-e] has -" (m "[a-c-e]" "-")
    val () = no "[a-c-e] has no d" (m "[a-c-e]" "d")
    val () = no "[z-a] matches nothing in range" (m "[z-a]" "m")
    val () = no "[z-a] not even its ends" (m "[z-a]" "z")
    val () = check "[!z-a] matches everything" (m "[!z-a]" "m")
    val () = check "trailing backslash is a literal" (m "a\\" "a\\")
    val () = no "trailing backslash needs the backslash" (m "a\\" "a")
    val () = check "unterminated [ is a literal" (m "a[bc" "a[bc")
    val () = no "unterminated [ is not a class" (m "a[bc" "ab")
    val () = check "[ alone" (m "[" "[")
    val () = check "[] is two literals" (m "[]" "[]")
    val () = check "[!] is three literals" (m "[!]" "[!]")
    val () = check "class then star" (m "[ab]*" "b anything")
    val () = check "? takes any byte" (m "?" "\255")
    val () = check "escaped letter is itself" (m "\\a" "a")

    val () = section "original API: consistency cases, one by one"
    val () =
        List.app (fn (p, s, e) =>
                     check ("\"" ^ p ^ "\" on \"" ^ s ^ "\" is " ^ Bool.toString e)
                           (m p s = e))
          [ ("*.txt", "readme.txt", true), ("*.txt", "readme.md", false)
          , ("data_???", "data_001", true), ("data_???", "data_1", false)
          , ("[A-Z]*", "Hello", true), ("[A-Z]*", "hello", false)
          , ("a?c*z", "abcxyz", true), ("", "", true)
          , ("*a", "banana", true), ("*a", "bananas", false)
          , ("b*n*s", "bananas", true), ("?*?", "x", false), ("?*?", "xy", true) ]

    val () = section "original API: matchPath corners"
    val () = check "class in a path" (G.matchPath "src/[a-c]*.sml" "src/b1.sml")
    val () = no "class never takes /" (G.matchPath "a[!x]b" "a/b")
    val () = no "class with / still never takes /" (G.matchPath "a[/]b" "a/b")
    val () = check "escape in a path" (G.matchPath "a/\\*" "a/*")
    val () = no "escaped star is not a wildcard" (G.matchPath "a/\\*" "a/b")
    val () = check "escaped slash matches a slash" (G.matchPath "a\\/b" "a/b")
    val () = check "** at the start" (G.matchPath "**/x" "p/q/x")
    val () = check "** alone takes the empty path" (G.matchPath "**" "")
    val () = check "** at the end takes one level" (G.matchPath "a/**" "a/b")
    val () = check "a/** takes a/" (G.matchPath "a/**" "a/")
    val () = no "a/** needs the slash" (G.matchPath "a/**" "a")
    val () = check "**/ skips an empty segment" (G.matchPath "**/x" "/x")
    val () = check "*** is ** then *" (G.matchPath "a***b" "a/x/b")
    val () = no "* stops at /" (G.matchPath "*" "a/b")
    val () = check "? in a segment" (G.matchPath "a/?/c" "a/b/c")
    val () = check "trailing slash kept" (G.matchPath "a/*/" "a/b/")
    val () = no "trailing slash required" (G.matchPath "a/*/" "a/b")

    val () = section "original API: expand corners"
    val () = checkStringList "escaped brace is not a group" (["\\{a,b}"], G.expand "\\{a,b}")
    val () = checkStringList "escaped comma stays in its alternative"
               (["a\\,b", "c"], G.expand "{a\\,b,c}")
    val () = checkStringList "empty alternatives" (["xz", "xyz"], G.expand "x{,y}z")
    val () = checkStringList "two empty alternatives" (["", ""], G.expand "{,}")
    val () = checkStringList "unterminated group is literal" (["a{b,c"], G.expand "a{b,c")
    val () = checkStringList "single alternative loses its braces" (["axb"], G.expand "a{x}b")
    val () = checkStringList "three levels" (["a", "bc", "bde", "bdf"],
                                            G.expand "{a,b{c,d{e,f}}}")
    val () = checkStringList "stray close brace" (["a}", "b}"], G.expand "{a,b}}")
    val () = checkStringList "empty string" ([""], G.expand "")

    val () = section "original API: validate / toRegexString corners"
    val () = check "validate message"
               (G.validate "x[" = SOME "unterminated '[' character class")
    val () = check "validate accepts a trailing backslash" (G.validate "a\\" = NONE)
    val () = check "validate accepts a reversed range" (G.validate "[z-a]" = NONE)
    val () = check "compileOpt of a valid class matches"
               (case G.compileOpt "[ab]" of SOME p => G.matches p "b" | NONE => false)
    val () = checkString "toRegexString escapes ] in a class"
               ("^[\\]a]$", G.toRegexString (G.compile "[]a]"))
    val () = checkString "toRegexString escapes ^ - and backslash in a class"
               ("^[a\\^\\-\\\\]$", G.toRegexString (G.compile "[a^\\-\\\\]"))
    val () = checkString "toRegexString escapes every special literal"
               ("^\\.\\^\\$\\+\\(\\)\\{\\}\\|$",
                G.toRegexString (G.compile ".^$+(){}|"))
    val () = checkString "toRegexString of an escaped star" ("^a\\*$", G.toRegexString (G.compile "a\\*"))
    val () = checkString "toRegexString of the empty pattern" ("^$", G.toRegexString (G.compile ""))
    val () = checkString "literalPrefix unescapes" ("a*b", G.literalPrefix (G.compile "a\\*b*"))
    val () = checkString "literalPrefix stops at a class" ("a", G.literalPrefix (G.compile "a[b]c"))
    val () = check "isLiteral of the empty pattern" (G.isLiteral (G.compile ""))
    val () = no "isLiteral with a class" (G.isLiteral (G.compile "[a]"))

    (* ================= exhaustive model checks ================= *)
    val () = section "model: * ? literals against dynamic programming"
    val pats4 = strings ("ab*?", 4)
    val subs4 = strings ("ab", 4)
    val () = sweep "matches" (pats4, subs4) (fn (p, s) => m p s = dpMatch (p, s))
    val () = sweep "matchesLinear" (pats4, subs4)
               (fn (p, s) => G.matchesLinear (G.compile p) s = dpMatch (p, s))
    val () = sweep "compileWith defaults" (pats4, subs4)
               (fn (p, s) => mw d p s = dpMatch (p, s))
    val () = sweep "matchPath without slashes" (strings ("a*?", 4), strings ("ab", 4))
               (fn (p, s) => G.matchPath p s = dpMatch (p, s))

    val () = section "model: compileWith defaults against matches"
    val patsC = strings ("a*?[]!-\\", 5)
    val subsC = strings ("a]-\\", 3)
    val () = sweep "classes and escapes" (patsC, subsC)
               (fn (p, s) => mw d p s = m p s
                             andalso G.matchesLinear (G.compile p) s = m p s)
    val patsN = strings ("aB*?[]!-", 4)
    val subsN = strings ("AaBb-", 3)
    val () = sweep "nocase" (patsN, subsN)
               (fn (p, s) =>
                   let val old = G.matches (G.caseInsensitive p) s
                   in mw (opts (false, false, true, false, false, false)) p s = old
                      andalso G.matchesLinear (G.caseInsensitive p) s = old
                   end)
    val () = sweep "nocase ranges over all of ASCII"
               (["[A-_]", "[0-Z]", "[!a-z]", "[^Q-b]", "[a-z_x]", "[@-`]", "[Z-a]"],
                List.tabulate (128, fn k => String.str (Char.chr k)))
               (fn (p, s) =>
                   mw (opts (false, false, true, false, false, false)) p s
                   = G.matches (G.caseInsensitive p) s)

    val () = section "model: compilePath against matchPath"
    val patsP = strings ("a/*?", 6)
    val subsP = strings ("a/", 5)
    val () = sweep "stars and slashes" (patsP, subsP)
               (fn (p, s) => G.matches (G.compilePath p) s = G.matchPath p s)
    val () = sweep "classes and escapes in paths"
               (strings ("a/*[]!\\", 5), strings ("a/]", 4))
               (fn (p, s) => G.matches (G.compilePath p) s = G.matchPath p s)
    (* half the subjects are random, half are the pattern with each wildcard
       replaced by random text, so that many of them match *)
    fun subjectFor p =
        String.translate
          (fn #"*" => randString ("ab/", 3)
            | #"?" => randString ("ab", 1)
            | #"\\" => ""
            | c => String.str c) p
    val randomPaths =
        List.tabulate
          (4000, fn k =>
                    let val p = randString ("aab//**?[]!-\\.", 10)
                    in (p, if k mod 2 = 0 then randString ("aab//.]", 6)
                           else subjectFor p)
                    end)
    val () = check "4000 random path patterns"
               (List.all (fn (p, s) => G.matches (G.compilePath p) s = G.matchPath p s)
                         randomPaths)
    val () = check "the random patterns are not all misses"
               (List.length (List.filter (fn (p, s) => G.matchPath p s) randomPaths) >= 300)

    val () = section "model: pathname / period / nocase against the fnmatch rules"
    val patsF = strings ("a.*?/", 5)
    val subsF = strings ("a./", 4)
    val () =
        List.app
          (fn (pn, pd, nc) =>
              sweep ("pathname=" ^ Bool.toString pn ^ " period=" ^ Bool.toString pd
                     ^ " nocase=" ^ Bool.toString nc)
                    (patsF, subsF)
                    (fn (p, s) =>
                        mw (opts (pn, pd, nc, false, false, false)) p s
                        = fnModel { pathname = pn, period = pd, nocase = nc, globstar = false } (p, s)))
          [ (true, false, false), (false, true, false), (true, true, false),
            (true, true, true) ]
    val () = sweep "nocase letters" (strings ("aB*?", 4), strings ("AabB", 3))
               (fn (p, s) =>
                   mw (opts (false, false, true, false, false, false)) p s
                   = fnModel { pathname = false, period = false, nocase = true,
                               globstar = false } (p, s))

    val () =
        List.app
          (fn pd =>
              sweep ("globstar, period=" ^ Bool.toString pd)
                    (strings ("a.*/", 6), subsF)
                    (fn (p, s) =>
                        mw (opts (true, pd, false, false, true, false)) p s
                        = fnModel { pathname = true, period = pd, nocase = false,
                                    globstar = true } (p, s)))
          [ false, true ]

    (* ================= options, by hand ================= *)
    val () = section "compileWith: pathname"
    val pn = opts (true, false, false, false, false, false)
    val () = no "* stops at /" (mw pn "*" "a/b")
    val () = check "*/* takes two segments" (mw pn "*/*" "a/b")
    val () = no "? is not /" (mw pn "a?b" "a/b")
    val () = no "[/] is not /" (mw pn "a[/]b" "a/b")
    val () = no "[!x] is not /" (mw pn "a[!x]b" "a/b")
    val () = check "[!x] is still y" (mw pn "a[!x]b" "ayb")
    val () = no "** is * without globstar" (mw pn "**" "a/b")
    val () = check "** is * without globstar (one segment)" (mw pn "**" "ab")
    val () = no "**/x is */x without globstar" (mw pn "**/x" "x")
    val () = check "**/x is */x without globstar (match)" (mw pn "**/x" "d/x")
    val () = check "without pathname / is ordinary" (mw d "*" "a/b")
    val () = check "without pathname ** is *" (mw d "a**b" "a/x/b")

    val () = section "compileWith: period"
    val pd = opts (false, true, false, false, false, false)
    val pp = opts (true, true, false, false, false, false)
    val pg = opts (true, true, false, false, true, false)
    val () = no "* skips dot files" (mw pd "*" ".profile")
    val () = check "* takes ordinary names" (mw pd "*" "profile")
    val () = check "a literal dot matches" (mw pd ".*" ".profile")
    val () = no "? is not a leading dot" (mw pd "?profile" ".profile")
    val () = no "[.] is not a leading dot" (mw pd "[.]profile" ".profile")
    val () = no "[!a] is not a leading dot" (mw pd "[!a]profile" ".profile")
    val () = check "an escaped dot is a literal dot" (mw pd "\\.profile" ".profile")
    val () = check "a later dot is free" (mw pd "a*" "a.b")
    val () = check "a later dot is free for ?" (mw pd "a?b" "a.b")
    val () = check "without pathname a/. is not leading" (mw pd "a/*" "a/.b")
    val () = no "with pathname a/. is leading" (mw pp "a/*" "a/.b")
    val () = check "with pathname a/.* matches" (mw pp "a/.*" "a/.b")
    val () = no "*/x skips a dot directory" (mw pp "*/x" ".git/x")
    val () = no "**/x skips a dot directory" (mw pg "**/x" ".git/x")
    val () = no "**/x skips a nested dot directory" (mw pg "**/x" "a/.git/x")
    val () = check "**/x takes ordinary directories" (mw pg "**/x" "a/b/x")
    val () = check "**/.git/x names the dot directory" (mw pg "**/.git/x" "a/.git/x")
    val () = no "a** does not run into a dot file" (mw pg "a**" "a/.b")
    val () = check "a** runs over ordinary names" (mw pg "a**" "a/b/c.d")
    val () = no "** alone skips a leading dot" (mw pg "**" ".a")
    val () = check "** alone takes the empty path" (mw pg "**" "")
    val () = no "**/* skips a dot file at the end" (mw pg "**/*" "a/.b")
    val () = check "period off: * takes dot files" (mw d "*" ".profile")
    (* a star that matches nothing does not make the next '.' a leading one *)
    val () =
        List.app
          (fn (name, o', p, s, e) =>
              let val pat = G.compileWith o' p in
                check (name ^ ": \"" ^ p ^ "\" on \"" ^ s ^ "\" is " ^ Bool.toString e)
                      (G.matches pat s = e andalso G.matchesLinear pat s = e
                       andalso reMatch (G.toEreString pat, s) = e)
              end)
          [ ("period", pd, "*.c", ".c", false), ("period", pd, "*.c", "a.c", true)
          , ("period", pd, "**.c", ".c", false), ("period", pd, "*.c", "..c", false)
          , ("period", pd, "a*.c", "a.c", true), ("period", pd, "a/*.c", "a/.c", true)
          , ("pathname period", pp, "a/*.c", "a/.c", false)
          , ("pathname period", pp, "a/*.c", "a/b.c", true)
          , ("pathname period", pp, "a/.c", "a/.c", true)
          , ("pathname period", pp, "a\\/.c", "a/.c", true)
          , ("pathname period", pp, "*\\.c", ".c", false)
          , ("pathname period globstar", pg, "**/*.sml", ".sml", false)
          , ("pathname period globstar", pg, "**/*.sml", "src/.sml", false)
          , ("pathname period globstar", pg, "**/*.sml", "src/a.sml", true)
          , ("pathname period globstar", pg, "**/.x", ".x", true)
          , ("pathname period globstar", pg, "**/.x", "a/b/.x", true)
          , ("pathname period globstar", pg, "**.x", ".x", false)
          , ("pathname period globstar", pg, "**.x", "a/.x", false)
          , ("pathname period globstar", pg, "**.x", "a/b.x", true)
          , ("pathname period globstar", pg, "a**.x", "a.x", true)
          , ("pathname period globstar", pg, "a**.x", "a/.x", false) ]

    val () = section "compileWith: noescape"
    val ne = opts (false, false, false, true, false, false)
    val () = check "backslash is a literal" (mw ne "a\\*" "a\\xyz")
    val () = no "so the star is live" (mw ne "a\\*" "a*")
    val () = check "backslash in a class is a member" (mw ne "[\\]" "\\")
    val () = check "[\\]] is a class then ]" (mw ne "[\\]]" "\\]")
    val () = check "trailing backslash" (mw ne "a\\" "a\\")
    val () = check "checkWith noescape has no trailing-backslash error"
               (G.checkWith ne "a\\" = NONE)

    val () = section "compileWith: globstar"
    val () = check "a**b crosses /" (mw G.pathOptions "a**b" "a/x/b")
    val () = check "**/**/x collapses" (mw G.pathOptions "**/**/x" "x")
    val () = check "x**/y" (mw G.pathOptions "x**/y" "x/q/y")
    val () = no "globstar without pathname is off"
               (mw (opts (false, false, false, false, true, false)) "**/x" "x")
    val () = check "globstar without pathname: ** is *"
               (mw (opts (false, false, false, false, true, false)) "**/x" "a/b/x")

    val () = section "compileWith: POSIX classes"
    val pc = opts (false, false, false, false, false, true)
    val ascii = List.tabulate (256, fn k => String.str (Char.chr k))
    fun members p = String.concat (List.filter (mw pc p) ascii)
    val () = checkString "[:digit:]" ("0123456789", members "[[:digit:]]")
    val () = checkString "[:xdigit:]" ("0123456789ABCDEFabcdef", members "[[:xdigit:]]")
    val () = checkString "[:upper:]" ("ABCDEFGHIJKLMNOPQRSTUVWXYZ", members "[[:upper:]]")
    val () = checkString "[:lower:]" ("abcdefghijklmnopqrstuvwxyz", members "[[:lower:]]")
    val () = checkInt "[:alpha:] size" (52, String.size (members "[[:alpha:]]"))
    val () = checkInt "[:alnum:] size" (62, String.size (members "[[:alnum:]]"))
    val () = checkString "[:blank:]" ("\t ", members "[[:blank:]]")
    val () = checkString "[:space:]" ("\t\n\v\f\r ", members "[[:space:]]")
    val () = checkString "[:punct:]" ("!\"#$%&'()*+,-./:;<=>?@[\\]^_`{|}~", members "[[:punct:]]")
    val () = checkInt "[:cntrl:] size" (33, String.size (members "[[:cntrl:]]"))
    val () = checkInt "[:print:] size" (95, String.size (members "[[:print:]]"))
    val () = checkInt "[:graph:] size" (94, String.size (members "[[:graph:]]"))
    val () = checkInt "[![:print:]] size" (161, String.size (members "[![:print:]]"))
    val () = checkString "two classes and a character" ("0123456789_abcdefghijklmnopqrstuvwxyz",
                                                       members "[[:digit:]_[:lower:]]")
    val () = checkString "[.x.] is one character" ("-", members "[[.-.]]")
    val () = checkString "[=x=] is one character" ("a", members "[[=a=]]")
    val () = checkString "[.].] holds a bracket" ("]", members "[[.].]]")
    val () = checkString "collating elements as range ends" ("abc", members "[[.a.]-[.c.]]")
    val () = checkString "a class then a literal -" ("-0123456789", members "[[:digit:]-]")
    val () = check "in context" (mw pc "v[[:digit:]]*.[[:alpha:]][[:alpha:]]" "v12.md")
    val () = check "unknown name: the bracket is literal" (mw pc "[[:nope:]]" "[:]")
    val () = check "unknown name: and not a class" (not (mw pc "[[:nope:]]" "n"))
    val () = check "[.ab.] is not an element: literal [" (mw pc "[[.ab.]]" "[.]")
    val () = check "a class as a range end is invalid: literal [" (mw pc "[a-[:digit:]]" "[a-d]")
    val () = check "classes off: [[:digit:]] is the old two-token pattern"
               (mw d "[[:digit:]]" "d]" andalso not (mw d "[[:digit:]]" "5"))
    val () = check "classes off agrees with compile"
               (mw d "[[:digit:]]" ":]" = m "[[:digit:]]" ":]")
    val () = checkString "nocase [:upper:] takes both cases"
               ("ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz",
                String.concat (List.filter (mw (opts (false, false, true, false, false, true))
                                               "[[:upper:]]") ascii))
    val () = check "pathname [[:punct:]] is not /"
               (not (mw (opts (true, false, false, false, false, true)) "[[:punct:]]" "/"))
    val () = check "classes and noescape together"
               (mw (opts (false, false, false, true, false, true)) "[\\[:digit:]]" "\\"
                andalso mw (opts (false, false, false, true, false, true)) "[\\[:digit:]]" "7")

    (* ================= guaranteed running time ================= *)
    val () = section "linear-time guards"
    val as200 = repeat ("a", 200)
    val () = no "a*a*a*a*a*b on 200 a (matchesLinear)"
               (G.matchesLinear (G.compile "a*a*a*a*a*b") as200)
    val () = no "a*a*a*a*a*b on 200 a (compileWith)" (mw d "a*a*a*a*a*b" as200)
    val () = check "a*a*a*a*a* on 200 a" (mw d "a*a*a*a*a*" as200)
    val stars20 = repeat ("a*", 20) ^ "b"
    val as5000 = repeat ("a", 5000)
    val () = no "twenty stars on 5000 a" (mw d stars20 as5000)
    val () = check "twenty stars on 5000 a and a b" (mw d stars20 (as5000 ^ "b"))
    val deep = repeat ("a/", 40)
    val () = no "ten **/a/ on forty segments, no b"
               (mw G.pathOptions (repeat ("**/a/", 10) ^ "b") (deep ^ "c"))
    val () = check "ten **/a/ on forty segments, with b"
               (mw G.pathOptions (repeat ("**/a/", 10) ^ "b") (deep ^ "b"))
    val big = repeat ("abcdefghij", 10000)
    val () = check "100000 byte subject, * at both ends" (mw d "*j*a*" big)
    val () = no "100000 byte subject, no match" (mw d "*jj*" big)
    val () = check "100000 byte subject, matchesLinear on a compile pattern"
               (G.matchesLinear (G.compile "abc*hij") big)
    val () = check "100000 byte literal pattern" (mw d big big)
    val () = no "100000 byte literal pattern, one byte short"
               (mw d big (String.substring (big, 0, 99999)))
    val () = check "100000 question marks" (mw d (repeat ("?", 100000)) big)
    val () = check "50000 classes" (mw d (repeat ("[a-j]", 50000)) (repeat ("abcde", 10000)))
    val () = check "30000 **/ in a row collapse"
               (mw G.pathOptions (repeat ("**/", 30000) ^ "x") "a/b/x")
    val bigPath = repeat ("dir/", 25000)
    val () = check "25000 segment path under **/" (mw G.pathOptions "**/leaf" (bigPath ^ "leaf"))
    val () = no "25000 segment path, wrong leaf" (mw G.pathOptions "**/leaf" (bigPath ^ "lea"))
    val () = check "100000 unclosed brackets compile to literals"
               (mw d (repeat ("[", 100000)) (repeat ("[", 100000)))
    val () = check "100000 unclosed brackets, classes on"
               (mw pc (repeat ("[", 100000)) (repeat ("[", 100000)))
    val badTail = repeat ("[x", 50000) ^ "[:nope:]]"
    val () = check "50000 brackets before a bad class name"
               (G.checkWith pc badTail = SOME (G.BadClassName 100000))
    val () = check "and it still compiles: literals, then the class [:nope:]"
               (mw pc badTail (repeat ("[x", 50000) ^ "n]")
                andalso not (mw pc badTail (repeat ("[x", 50000) ^ "x]")))
    val () = check "check on 100000 unclosed brackets"
               (G.check (repeat ("[", 100000)) = SOME (G.UnterminatedClass 0))
    val () = check "matchesLinear on a compile pattern of 100000 tokens"
               (G.matchesLinear (G.compile (repeat ("?[a-j]", 50000))) big
                andalso not (G.matchesLinear (G.compile (repeat ("?[a-i]", 50000))) big))
    val manyItems = "[" ^ repeat ("a-cx", 25000) ^ "q]"
    val () = check "a class with 50000 items"
               (mw d manyItems "q" andalso mw d manyItems "b" andalso not (mw d manyItems "d")
                andalso G.check manyItems = NONE)
    val () = checkString "and its printed form" ("^[a-cqx]$", G.toEreString (G.compileWith d manyItems))
    val () = checkInt "escape of 100000 stars" (200000, String.size (G.escape (repeat ("*", 100000))))
    val () = checkInt "toEreString of a 100000 token pattern"
               (400002, String.size (G.toEreString (G.compilePath (repeat ("?", 100000)))))
    val () = checkInt "literalDir of a 100000 byte prefix"
               (100000, String.size (G.literalDir (G.compilePath (repeat ("abcd/", 20000) ^ "*"))))
    val () = checkInt "filter with a compileWith pattern over 100000 names"
               (10000, List.length (G.filter (G.compileWith d "*7")
                                             (List.tabulate (100000, Int.toString))))

    (* ================= introspection ================= *)
    val () = section "toString / optionsOf / literalPrefix / literalDir"
    val () = checkString "toString of compile" ("a*[b]\\?", G.toString (G.compile "a*[b]\\?"))
    val () = checkString "toString of caseInsensitive" ("AbC*", G.toString (G.caseInsensitive "AbC*"))
    val () = checkString "toString of compileWith" ("**/x", G.toString (G.compilePath "**/x"))
    val () = check "toString of compileOpt"
               (Option.map G.toString (G.compileOpt "q?") = SOME "q?")
    val () = checkStringList "toString of compileBrace" (["ac", "bc"],
                                                        List.map G.toString (G.compileBrace "{a,b}c"))
    val () = check "optionsOf compile" (G.optionsOf (G.compile "a") = G.defaults)
    val () = check "optionsOf caseInsensitive"
               (G.optionsOf (G.caseInsensitive "a") = opts (false, false, true, false, false, false))
    val () = check "optionsOf compilePath" (G.optionsOf (G.compilePath "a") = G.pathOptions)
    val () = check "pathOptions" (G.pathOptions = opts (true, false, false, false, true, false))
    val () = checkString "literalPrefix of a path pattern" ("src/lib/a", G.literalPrefix (G.compilePath "src/lib/a*.sml"))
    val () = checkString "literalPrefix stops at **" ("src/", G.literalPrefix (G.compilePath "src/**/x"))
    val () = checkString "literalPrefix nocase" ("12/", G.literalPrefix (G.compileWith (opts (true, false, true, false, false, false)) "12/ab"))
    val () = check "isLiteral path" (G.isLiteral (G.compilePath "a/b.c"))
    val () = no "isLiteral path with ?" (G.isLiteral (G.compilePath "a/?"))
    val () = no "isLiteral nocase letter" (G.isLiteral (G.compileWith (opts (false, false, true, false, false, false)) "a"))
    val () = checkString "literalDir cuts back to the slash" ("src/lib/", G.literalDir (G.compilePath "src/lib/a*.sml"))
    val () = checkString "literalDir of a literal path" ("a/b/", G.literalDir (G.compilePath "a/b/c"))
    val () = checkString "literalDir with no slash" ("", G.literalDir (G.compilePath "*.sml"))
    val () = checkString "literalDir of a bare name" ("", G.literalDir (G.compile "name"))
    val () = checkString "literalDir of a compile pattern" ("src/", G.literalDir (G.compile "src/*.sml"))
    val () = checkString "literalDir keeps a root slash" ("/", G.literalDir (G.compilePath "/*"))
    val () = checkString "literalDir nocase stops at letters" ("", G.literalDir (G.caseInsensitive "SRC/*"))
    val () = checkStringList "filter takes a compileWith pattern"
               (["a/x.sml", "a/b/x.sml"],
                G.filter (G.compilePath "a/**/*.sml") ["a/x.sml", "b/x.sml", "a/b/x.sml", "a/x.txt"])
    val (py, pnn) = G.partition (G.compileWith pp "*") ["a", ".a", "b/c", "b"]
    val () = checkStringList "partition takes a compileWith pattern (in)" (["a", "b"], py)
    val () = checkStringList "partition takes a compileWith pattern (out)" ([".a", "b/c"], pnn)

    (* ================= regular expressions ================= *)
    val () = section "regex model self-test"
    val () = check "literal" (reMatch ("^ab$", "ab") andalso not (reMatch ("^ab$", "abc")))
    val () = check "star and dot" (reMatch ("^a.*b$", "axyb") andalso not (reMatch ("^a.*b$", "axy")))
    val () = check "alternation" (reMatch ("^(ab|c)d$", "cd") andalso reMatch ("^(ab|c)d$", "abd")
                                  andalso not (reMatch ("^(ab|c)d$", "ad")))
    val () = check "optional group" (reMatch ("^a(bc)?d$", "ad") andalso reMatch ("^a(bc)?d$", "abcd")
                                     andalso not (reMatch ("^a(bc)?d$", "abd")))
    val () = check "bracket with ] first" (reMatch ("^[]a]$", "]") andalso not (reMatch ("^[]a]$", "b")))
    val () = check "negated bracket" (reMatch ("^[^a-c]$", "d") andalso not (reMatch ("^[^a-c]$", "b")))
    val () = check ".^ never matches" (not (reMatch ("^a.^$", "ab")) andalso not (reMatch ("^.^$", "")))
    val () = check "starred group" (reMatch ("^(a*/)*$", "a//aa/") andalso not (reMatch ("^(a*/)*$", "a/b")))

    val () = section "toEreString: spelling"
    val () = checkString "star" ("^a.*b$", G.toEreString (G.compile "a*b"))
    val () = checkString "literal specials" ("^\\.\\[\\(x\\)$", G.toEreString (G.compile ".\\[(x)"))
    val () = checkString "class" ("^[a-c]$", G.toEreString (G.compile "[abc]"))
    val () = checkString "two members are not a range" ("^[ab]$", G.toEreString (G.compile "[a-b]"))
    val () = checkString "] first, - last" ("^[]a-]$", G.toEreString (G.compile "[]a-]"))
    val () = checkString "^ is moved off the front" ("^[a^]$", G.toEreString (G.compile "[\\^a]"))
    val () = checkString "^ and - alone" ("^[-^]$", G.toEreString (G.compile "[\\^-]"))
    val () = checkString "backslash is doubled, [ is late" ("^[a[\\\\]$", G.toEreString (G.compile "[\\\\\\[a]"))
    val () = checkString "one member is a literal" ("^\\.$", G.toEreString (G.compile "[.]"))
    val () = checkString "a reversed range never matches" ("^a.^b$", G.toEreString (G.compile "a[z-a]b"))
    val () = checkString "a negated reversed range is any character" ("^.$", G.toEreString (G.compile "[!z-a]"))
    val () = checkString "a small negated class stays negated" ("^[^0-9]$", G.toEreString (G.compile "[!0-9]"))
    val () = checkString "nocase letter" ("^[Aa]1$", G.toEreString (G.caseInsensitive "a1"))
    val () = checkString "nocase class" ("^[A-Z_a-z]$", G.toEreString (G.caseInsensitive "[a-z_]"))
    val () = checkString "path star and question" ("^[^/]*/[^/]$", G.toEreString (G.compilePath "*/?"))
    val () = checkString "path **/" ("^([^/]*/)*x$", G.toEreString (G.compilePath "**/x"))
    val () = checkString "path inner **" ("^a.*b$", G.toEreString (G.compilePath "a**b"))
    val () = checkString "path negated class gains /" ("^[^/a]$", G.toEreString (G.compilePath "[!a]"))
    val () = checkString "period star" ("^([^.].*)?$", G.toEreString (G.compileWith pd "*"))
    val () = checkString "period star then ?" ("^([^.].*.|[^.])$", G.toEreString (G.compileWith pd "*?"))
    val () = checkString "pathname period star" ("^([^./][^/]*)?/x$", G.toEreString (G.compileWith pp "*/x"))
    val () = checkString "period star then a dot" ("^[^.].*\\.c$", G.toEreString (G.compileWith pd "*.c"))
    val () = checkString "period **/ star then a dot"
               ("^(([^./][^/]*)?/)*[^./][^/]*\\.sml$", G.toEreString (G.compileWith pg "**/*.sml"))
    val () = checkString "a set with byte 0 is written negated"
               ("^[^] -,.-Z_-~\128-\255[\\\\^-]$", G.toEreString (G.compileWith pc "[[:cntrl:]]"))
    val () = checkString "a set without byte 0 is not" ("^[]\001-,.-Z_-\255[\\\\^-]$",
                  G.toEreString (G.compile "[!\000]"))
    val () = checkString "named class" ("^[0-9]$", G.toEreString (G.compileWith pc "[[:digit:]]"))
    val () = checkString "toRegexString of a compileWith pattern is toEreString"
               ("^([^/]*/)*[^/]*\\.sml$", G.toRegexString (G.compilePath "**/*.sml"))

    val () = section "toEreString: same language as the matcher"
    val subsR = strings ("a./", 4)
    fun agree name (o' : G.options) pats =
        let
          val bad = List.find (fn p => not (regexAgrees G.toEreString subsR (G.compileWith o' p))) pats
        in
          case bad of
              NONE => check (name ^ " (" ^ Int.toString (List.length pats * List.length subsR)
                             ^ " cases)") true
            | SOME p => check (name ^ ": first failure pattern \"" ^ String.toString p ^ "\"") false
        end
    val patsR = strings ("a.*?/", 5)
    val () = agree "defaults" d patsR
    val () = agree "pathname" pn patsR
    val () = agree "period" pd patsR
    val () = agree "pathname period" pp patsR
    val () = agree "pathname globstar" G.pathOptions patsR
    val () = agree "pathname period globstar" pg patsR
    val () = agree "pathname period globstar, longer" pg (strings ("a.*/", 7))
    val () = agree "pathname period globstar, ? after stars" pg
               (List.filter (String.isSubstring "*?") (strings (".*?/", 7)))
    val patsRC = strings ("a.[]!-^\\/", 4)
    val () = agree "classes, defaults" d patsRC
    val () = agree "classes, pathname period globstar" pg patsRC
    val () = agree "nocase" (opts (true, true, true, false, true, false)) (strings ("aB.*[]", 4))
    val () = agree "an escaped slash starts a segment too" pg
               (List.filter (String.isSubstring "\\/") (strings ("a.*?\\/", 5)))
    val () = no "an escaped slash starts a segment: the matcher" (mw pp "a\\/*" "a/.b")
    val () = checkString "an escaped slash starts a segment: the expression"
               ("^a/([^./][^/]*)?$", G.toEreString (G.compileWith pp "a\\/*"))
    val subsA = strings ("a]^-[\\", 2)
    val () = check "toEreString of compile patterns over bracket specials"
               (List.all (fn p => regexAgrees G.toEreString subsA (G.compile p))
                         (strings ("a[]^-\\!", 5)))
    val () = check "toRegexString of compile patterns over bracket specials"
               (List.all (fn p => regexAgrees G.toRegexString subsA (G.compile p))
                         (strings ("a[]^-\\!", 5)))
    val () = check "every one-byte class, rendered and matched back"
               (List.all
                  (fn k =>
                      let
                        val c = Char.chr k
                        val p = G.compile ("[\\" ^ String.str c ^ "x]")
                        val t = parseRe (G.toEreString p)
                      in
                        reMatchTree (t, String.str c) andalso reMatchTree (t, "x")
                        andalso not (reMatchTree (t, if c = #"y" then "z" else "y"))
                      end)
                  (List.tabulate (256, fn k => k)))

    (* regcomp takes a C string: the expression must not contain byte 0, and
       must still be right about a subject that does *)
    val nulPats = ["\000", "a\000b", "[\000]", "[!\000]", "[\000a]", "[\000-\031]", "[!a]",
                   "[!\001-\255]", "[\000-\255]", "[!b-\255]", "?", "*", "*\000", "*?a"]
                  @ List.map (fn n => "[[:" ^ n ^ ":]]")
                             ["cntrl", "space", "print", "alpha", "punct"]
    val nulSubs = "" :: "a\000b" :: "\000\000"
                  :: List.tabulate (256, fn k => String.str (Char.chr k))
    val () = check "no expression contains a NUL byte, and NUL subjects agree"
               (List.all
                  (fn (pathname, period, nocase) =>
                      List.all
                        (fn p =>
                            let val pat = G.compileWith (opts (pathname, period, nocase, false,
                                                               false, true)) p
                            in not (Char.contains (G.toEreString pat) #"\000")
                               andalso regexAgrees G.toEreString nulSubs pat
                            end)
                        nulPats)
                  [ (false, false, false), (true, true, false), (false, false, true) ])

    (* ================= errors and quoting ================= *)
    val () = section "check / checkWith / errorToString"
    val () = check "well formed" (G.check "a*[b-d]\\?" = NONE)
    val () = check "unterminated class" (G.check "ab[cd" = SOME (G.UnterminatedClass 2))
    val () = check "trailing backslash" (G.check "abc\\" = SOME (G.TrailingBackslash 3))
    val () = check "an escaped backslash is not trailing" (G.check "abc\\\\" = NONE)
    val () = check "reversed range" (G.check "x[a-cz-y]" = SOME (G.ReversedRange 5))
    val () = check "equal ends are not reversed" (G.check "[a-a]" = NONE)
    val () = check "first error wins" (G.check "[b-a][" = SOME (G.ReversedRange 1))
    val () = check "a reversed range after a bracket member" (G.check "[x[b-a]" = SOME (G.ReversedRange 3))
    val () = check "unterminated before trailing" (G.check "[a\\" = SOME (G.UnterminatedClass 0))
    val () = check "[] is unterminated" (G.check "[]" = SOME (G.UnterminatedClass 0))
    val () = check "class names are unknown to check" (G.check "[[:nope:]]" = NONE)
    val () = check "bad class name" (G.checkWith pc "ab[x[:nope:]]" = SOME (G.BadClassName 4))
    val () = check "unfinished class name" (G.checkWith pc "[[:alpha" = SOME (G.BadClassName 1))
    val () = check "bad collating element" (G.checkWith pc "[[.ab.]]" = SOME (G.BadClassName 1))
    val () = check "class as range end" (G.checkWith pc "[a-[:digit:]]" = SOME (G.BadClassName 3))
    val () = check "good class name" (G.checkWith pc "[[:alpha:][.-.]]" = NONE)
    val () = checkInt "errorOffset" (7, G.errorOffset (G.ReversedRange 7))
    val () = checkString "message: unterminated"
               ("unterminated '[' character class at offset 2", errStr (G.check "ab[cd"))
    val () = checkString "message: trailing backslash"
               ("trailing backslash at offset 0", errStr (G.check "\\"))
    val () = checkString "message: reversed range"
               ("reversed range in character class at offset 1", errStr (G.check "[z-a]"))
    val () = checkString "message: bad item"
               ("bad [: :], [. .] or [= =] item in character class at offset 1",
                errStr (G.checkWith pc "[[:x:]]"))
    val patsE = strings ("a[]\\-!", 5)
    val () = check "validate rejects only what check rejects"
               (List.all (fn p => not (Option.isSome (G.validate p))
                                  orelse Option.isSome (G.check p)) patsE)
    val () = check "validate is SOME exactly when some class is unterminated"
               (List.all (fn p =>
                             case G.check p of
                                 SOME (G.UnterminatedClass _) => Option.isSome (G.validate p)
                               | NONE => G.validate p = NONE
                               | _ => true) patsE)
    val () = check "patterns check accepts are literal-free of surprises: compile agrees"
               (List.all (fn p => G.check p <> NONE orelse Option.isSome (G.compileOpt p)) patsE)

    val () = section "escape"
    val () = checkString "escape quotes the six specials" ("\\*\\?\\[\\\\\\{\\}", G.escape "*?[\\{}")
    val () = checkString "escape leaves the rest" ("a.b]c,d/e-!^", G.escape "a.b]c,d/e-!^")
    val () = checkString "escape of the empty string" ("", G.escape "")
    val subsQ = strings ("a*?[]\\{},/", 4)
    val () = check ("matchString (escape s) s, " ^ Int.toString (List.length subsQ) ^ " strings")
               (List.all (fn s => m (G.escape s) s) subsQ)
    val () = check "matchPath (escape s) s" (List.all (fn s => G.matchPath (G.escape s) s) subsQ)
    val () = check "expand (escape s) = [escape s]"
               (List.all (fn s => G.expand (G.escape s) = [G.escape s]) subsQ)
    val () = check "expandBraces (escape s) = [escape s]"
               (List.all (fn s => G.expandBraces (G.escape s) = [G.escape s]) subsQ)
    val () = check "an escaped pattern is literal"
               (List.all (fn s => G.isLiteral (G.compile (G.escape s))
                                  andalso G.literalPrefix (G.compile (G.escape s)) = s) subsQ)
    val () = check "an escaped string matches nothing else"
               (List.all (fn s => List.all (fn t => s = t orelse not (m (G.escape s) t))
                                           (strings ("a*[", 3)))
                         (strings ("a*[", 3)))
    val () = no "escape is not for noescape patterns" (mw ne (G.escape "*") "*")
    val () = check "escape passes check" (List.all (fn s => G.check (G.escape s) = NONE) subsQ)

    (* ================= brace expansion ================= *)
    val () = section "expandBraces: groups"
    val e = G.expandBraces
    val () = checkStringList "simple" (["ac", "bc"], e "{a,b}c")
    val () = checkStringList "product" (["ax", "ay", "bx", "by"], e "{a,b}{x,y}")
    val () = checkStringList "nested" (["a1", "a2", "b"], e "{a{1,2},b}")
    val () = checkStringList "nested on both sides" (["pa1q", "pa2q", "pbq", "pc3q", "pc4q"],
                                                    e "p{a{1,2},b,c{3,4}}q")
    val () = checkStringList "no braces" (["plain"], e "plain")
    val () = checkStringList "empty string" ([""], e "")
    val () = checkStringList "empty alternatives" (["xz", "xyz"], e "x{,y}z")
    val () = checkStringList "two empty alternatives" (["", ""], e "{,}")
    val () = checkStringList "{x} is unchanged" (["a{x}b"], e "a{x}b")
    val () = checkStringList "{} is unchanged" (["a{}b"], e "a{}b")
    val () = checkStringList "a group inside a single-item brace" (["{ab}", "{ac}"], e "{a{b,c}}")
    val () = checkStringList "unmatched { is literal, scanning goes on" (["{ab", "{ac"], e "{a{b,c}")
    val () = checkStringList "unmatched { before a group" (["{a,b", "{a,c"], e "{a,{b,c}")
    val () = checkStringList "unterminated group" (["a{b,c"], e "a{b,c")
    val () = checkStringList "stray }" (["a}", "b}"], e "{a,b}}")
    val () = checkStringList "stray } first" (["}a", "}b"], e "}{a,b}")
    val () = checkStringList "comma outside a group" (["a,b"], e "a,b")
    val () = checkStringList "escaped open brace" (["\\{a,b}"], e "\\{a,b}")
    val () = checkStringList "escaped comma" (["a\\,b", "c"], e "{a\\,b,c}")
    val () = checkStringList "escaped close brace" (["{a,b\\}"], e "{a,b\\}")
    val () = checkStringList "trailing backslash" (["a\\", "b\\"], e "{a,b}\\")
    val () = checkStringList "${ is not a group" (["${HOME}/x"], e "${HOME}/x")
    val () = checkStringList "${ with commas is not a group" (["${a,b}"], e "${a,b}")
    val () = checkStringList "a group after ${}" (["a${x,y}b1", "a${x,y}b2"], e "a${x,y}b{1,2}")
    val () = checkStringList "$ alone is ordinary" (["$", "$xa", "$xb"], e "$" @ e "$x{a,b}")
    val () = checkStringList "order is left to right, outer first"
               (["a-1", "a-2", "b-1", "b-2", "c-1", "c-2"], e "{a,b,c}-{1,2}")
    val () = checkStringList "differs from expand on {x}" (["axb"], G.expand "a{x}b")

    val () = section "expandBraces: sequences"
    val () = checkStringList "ascending" (["1", "2", "3", "4", "5"], e "{1..5}")
    val () = checkStringList "descending" (["3", "2", "1"], e "{3..1}")
    val () = checkStringList "one term" (["4"], e "{4..4}")
    val () = checkStringList "through zero" (["-2", "-1", "0", "1", "2"], e "{-2..2}")
    val () = checkStringList "negative descending" (["-1", "-2", "-3"], e "{-1..-3}")
    val () = checkStringList "step" (["1", "4", "7", "10"], e "{1..10..3}")
    val () = checkStringList "step that overshoots" (["1", "4", "7"], e "{1..9..3}")
    val () = checkStringList "step downwards" (["10", "6", "2"], e "{10..1..4}")
    val () = checkStringList "the sign of the step is ignored" (["1", "3", "5"], e "{1..5..-2}")
    val () = checkStringList "a zero step is 1" (["1", "2", "3"], e "{1..3..0}")
    val () = checkStringList "zero padding" (["08", "09", "10"], e "{08..10}")
    val () = checkStringList "padding from the second bound" (["008", "009", "010"], e "{8..010}")
    val () = checkStringList "padding to the wider bound" (["001", "002", "003"], e "{1..003}")
    val () = checkStringList "padding with a sign" (["-01", "000", "001"], e "{-01..1}")
    val () = checkStringList "a lone 0 does not pad" (["0", "1", "2"], e "{0..2}")
    val () = checkStringList "a lone 0 does not pad a wider bound"
               (["0", "5", "10"], e "{0..10..5}")
    val () = checkStringList "a lone -0 does not pad" (["0", "-1", "-2"], e "{-0..-2}")
    val () = checkStringList "letters" (["a", "b", "c", "d", "e"], e "{a..e}")
    val () = checkStringList "letters descending" (["E", "D", "C"], e "{E..C}")
    val () = checkStringList "letters with a step" (["a", "d", "g"], e "{a..h..3}")
    val () = checkStringList "letters across the cases step through codes"
               (["Y", "Z", "[", "\\", "]", "^", "_", "`", "a"], e "{Y..a}")
    val () = checkStringList "sequence with text around" (["f1.c", "f2.c"], e "f{1..2}.c")
    val () = checkStringList "sequence times group" (["1a", "1b", "2a", "2b"], e "{1..2}{a,b}")
    val () = checkStringList "sequence inside a group" (["x", "1", "2", "3"], e "{x,{1..3}}")
    val () = checkStringList "a comma makes it a group" (["1..3", "x"], e "{1..3,x}")
    val () = checkStringList "mixed letter and number" (["{a..3}"], e "{a..3}")
    val () = checkStringList "two letters is not a term" (["{aa..c}"], e "{aa..c}")
    val () = checkStringList "one dot" (["{1.3}"], e "{1.3}")
    val () = checkStringList "three dots" (["{1...3}"], e "{1...3}")
    val () = checkStringList "missing bound" (["{1..}"], e "{1..}")
    val () = checkStringList "missing step" (["{1..3..}"], e "{1..3..}")
    val () = checkStringList "a letter step" (["{1..3..a}"], e "{1..3..a}")
    val () = checkStringList "a plus sign" (["{+1..3}"], e "{+1..3}")
    val () = checkStringList "non-letter characters" (["{!..%}"], e "{!..%}")
    val () = checkStringList "spaces" (["{1 ..3}"], e "{1 ..3}")
    val () = checkStringList "nine digits are a number"
               (["999999998", "999999999"], e "{999999998..999999999}")
    val () = checkStringList "ten digits stay literal" (["{1..3000000000}"], e "{1..3000000000}")
    val () = checkStringList "ten digit step stays literal" (["{1..3..1000000000}"], e "{1..3..1000000000}")
    val () = checkStringList "leading zeros do not count as digits"
               (["0000000000001", "0000000000002"], e "{0000000000001..2}")
    val () = checkStringList "widest range with the widest step"
               (["-999999999", "0", "999999999"], e "{-999999999..999999999..999999999}")
    val () = checkStringList "widest range, a step just short of the end"
               (["-999999999", "0"], e "{-999999999..999999998..999999999}")
    val () = check "a 40 digit bound does not raise"
               (e "{1..1234567890123456789012345678901234567890}"
                = ["{1..1234567890123456789012345678901234567890}"])

    val () = section "expandBracesAtMost"
    val am = G.expandBracesAtMost
    val () = check "under the limit" (am 4 "{a,b}{c,d}" = SOME ["ac", "ad", "bc", "bd"])
    val () = check "over the limit" (am 3 "{a,b}{c,d}" = NONE)
    val () = check "no braces counts one" (am 1 "abc" = SOME ["abc"])
    val () = check "limit zero" (am 0 "abc" = NONE)
    val () = check "negative limit" (am ~5 "abc" = NONE)
    val () = check "sequence over the limit" (am 999 "{1..1000}" = NONE)
    val () = check "sequence at the limit"
               (Option.map List.length (am 1000 "{1..1000}") = SOME 1000)
    val () = check "nested count is 15" (Option.map List.length (am 15 "{a,b{1..3},c}{x,{y,z}}") = SOME 15)
    val () = check "nested count is not 14" (am 14 "{a,b{1..3},c}{x,{y,z}}" = NONE)
    val () = check "2^200 strings are refused at once" (am 1000000 (repeat ("{a,b}", 200)) = NONE)
    val () = check "a billion-term sequence is refused at once"
               (am 1000000 "{1..999999999}" = NONE)
    val () = check "the largest limit does not overflow"
               (am (!intMaxRef) (repeat ("{a,b}", 200)) = NONE
                andalso Option.isSome (am (!intMaxRef) "{a,b}"))
    (* two alternatives that each expand to more than half of maxInt strings:
       their sum must be refused, not computed *)
    val half = !intMaxRef div 2
    fun moreThanHalf (c, acc) =
        if c > half then String.concat acc
        else if c <= half div 999999999
        then moreThanHalf (c * 999999999, "{1..999999999}" :: acc)
        else let val k = half div c + 1
             in moreThanHalf (c * k, ("{1.." ^ Int.toString k ^ "}") :: acc) end
    val huge = moreThanHalf (1, [])
    val () = check "a sum of alternatives past maxInt is refused"
               ((am (!intMaxRef) ("{" ^ huge ^ "," ^ huge ^ "}") = NONE) handle _ => false)
    val () = check "agrees with expandBraces when it answers"
               (List.all (fn s => case am 50 s of
                                      SOME xs => xs = e s
                                    | NONE => List.length (e s) > 50)
                         (strings ("a{},.1", 6)))

    val () = section "expandBraces: model and scale"
    (* with no sequences, no ${ and no escapes, expand and expandBraces agree
       whenever every brace is paired and every group has a comma *)
    val () = check "agrees with expand on well-formed comma groups"
               (List.all (fn s => e s = G.expand s)
                         ["{a,b}", "x{a,b}y{c,d}z", "{a,{b,c},d}", "{{a,b},{c,d}}",
                          "{a,b}{c,d}{e,f}", "{,a}{b,}", "{a,b,c,d,e,f,g}"])
    val () = check "every result has no structural brace left when input is well formed"
               (List.all (fn s => not (Char.contains s #"{")) (e "{a,b{c,d{e,f}}}x{1..3}"))
    val () = checkInt "one string per alternative, 100000 alternatives"
               (100000, List.length (e ("{" ^ repeat ("ab,", 99999) ^ "ab}")))
    val () = checkInt "{1..100000}" (100000, List.length (e "{1..100000}"))
    val () = checkString "last of {1..100000}" ("100000", List.last (e "{1..100000}"))
    val nest = repeat ("{", 100000) ^ "a,b" ^ repeat ("}", 100000)
    val nested = e nest
    val () = checkInt "100000 nested braces give two strings" (2, List.length nested)
    val () = checkInt "and keep the 99999 outer pairs" (2 * 99999 + 1, String.size (List.hd nested))
    val () = checkStringList "100000 unmatched open braces"
               ([repeat ("{", 100000) ^ "a", repeat ("{", 100000) ^ "b"],
                e (repeat ("{", 100000) ^ "{a,b}"))
    val () = checkInt "100000 single-item groups in a row are one string"
               (1, List.length (e (repeat ("{x}", 100000))))
    val () = checkIntList "long text around a group"
               ([200001, 200001], List.map String.size (e (big ^ "{a,b}" ^ big)))
    val () = checkInt "a 100000 byte literal" (100000, String.size (List.hd (e big)))
    val () = checkIntList "a bound with 100000 leading zeros pads every term"
               ([100001, 100001, 100001],
                List.map String.size (e ("{" ^ repeat ("0", 100000) ^ "1..3}")))
    val () = checkStringList "a step with 100000 leading zeros"
               (["1", "3", "5"], e ("{1..5.." ^ repeat ("0", 100000) ^ "2}"))
    val () = checkInt "100000 unclosed ${ are copied" (200000, String.size (List.hd (e (repeat ("${", 100000)))))
    val () = checkInt "100000 closed ${} are copied" (1, List.length (e (repeat ("${a,b}", 100000))))
    val () = check "expandBracesAtMost on 100000 nested braces"
               (am 2 nest = SOME nested andalso am 1 nest = NONE)

    (* what the signature says about size: at most n strings, each no longer
       than the input *)
    val () = check "no result string is longer than the input"
               (List.all
                  (fn s => case am 1000 s of
                               NONE => true
                             | SOME xs => List.length xs <= 1000
                                          andalso List.all (fn x => String.size x <= String.size s) xs)
                  (["{1..1000}", "{-9..9}", "{-01..1}", "{1..-01}", "{" ^ repeat ("0", 500) ^ "..999}",
                    "{1..9}" ^ repeat ("x", 500), "{a..z}{a..z}", "{z..a..0}"]
                   @ List.tabulate (20000, fn _ => randString ("{{}},,..-0019ab$\\", 14))))

    (* ================= hostile input ================= *)
    val () = section "no exception escapes"
    val allOpts =
        List.tabulate (64, fn k => opts (k mod 2 = 1, (k div 2) mod 2 = 1, (k div 4) mod 2 = 1,
                                         (k div 8) mod 2 = 1, (k div 16) mod 2 = 1, (k div 32) mod 2 = 1))
    val hostile =
        List.tabulate (1200, fn k =>
          if k mod 3 = 0 then CharVector.tabulate (rand 24, fn _ => Char.chr (rand 256))
          else if k mod 3 = 1 then randString ("[]:.=-!^\\*?/a[[", 16)
          else randString ("{},.$\\-0123456789az", 20))
    fun quiet f = (ignore (f ()); true) handle _ => false
    val () = check "compileWith, matches, introspection and printing on 1200 hostile strings, 64 option sets"
               (List.all
                  (fn s =>
                      List.all
                        (fn o' =>
                            quiet (fn () =>
                                      let val p = G.compileWith o' s
                                      in (G.matches p s, G.matches p "", G.matchesLinear p "a/.b",
                                          G.isLiteral p, G.literalPrefix p, G.literalDir p,
                                          G.toEreString p, G.toRegexString p, G.toString p,
                                          G.checkWith o' s)
                                      end))
                        allOpts)
                  hostile)
    val () = check "the printed expression of every hostile pattern parses"
               (List.all
                  (fn s => List.all (fn o' => quiet (fn () => parseRe (G.toEreString (G.compileWith o' s))))
                                    allOpts)
                  (List.filter (fn s => CharVector.all (fn c => Char.ord c < 128) s) hostile))
    val () = check "compile-pattern functions on hostile strings"
               (List.all
                  (fn s => quiet (fn () =>
                                     let val p = G.compile s
                                     in (G.matchesLinear p s, G.toEreString p, G.literalDir p, G.toString p,
                                         G.optionsOf p, G.check s, Option.map G.errorToString (G.check s),
                                         G.escape s, G.matchString (G.escape s) s)
                                     end))
                  hostile)
    val () = check "escape round trip on hostile strings"
               (List.all (fn s => G.matchString (G.escape s) s) hostile)
    val () = check "expandBraces and expandBracesAtMost on hostile strings"
               (List.all
                  (fn s => quiet (fn () =>
                                     case G.expandBracesAtMost 5000 s of
                                         SOME xs => xs = G.expandBraces s
                                       | NONE => true))
                  hostile)
    val () = check "expandBracesAtMost with extreme limits on hostile strings"
               (List.all
                  (fn s => quiet (fn () => (G.expandBracesAtMost (~ (!intMaxRef)) s,
                                            G.expandBracesAtMost 0 s,
                                            G.expandBracesAtMost 1 s)))
                  hostile)
  in
    ()
  end
end
