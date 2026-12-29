structure Tests = struct open Harness structure S = Sh
fun run () = let
  val () = section "tokenize"
  val () = checkStringList "plain words" (["echo","hi"], S.tokenize "echo hi")
  val () = checkStringList "collapses spaces" (["a","b"], S.tokenize "  a   b ")
  val () = checkStringList "double quotes group" (["echo","hello world"], S.tokenize "echo \"hello world\"")
  val () = checkStringList "single quotes group" (["echo","a b c"], S.tokenize "echo 'a b c'")
  val () = checkStringList "operators are tokens" (["a","|","b"], S.tokenize "a | b")
  val () = checkStringList "andor operators" (["a","&&","b","||","c"], S.tokenize "a && b || c")
  val () = checkStringList "semicolon token" (["a",";","b"], S.tokenize "a ; b")
  val () = checkStringList "operator without spaces" (["a","|","b"], S.tokenize "a|b")
  val () = checkStringList "escaped space" (["a b"], S.tokenize "a\\ b")

  val () = section "basic builtins"
  val () = checkEq "echo" (S.Echo ["hi"], S.parseLine "echo hi")
  val () = checkEq "echo multi" (S.Echo ["a","b","c"], S.parseLine "echo a b c")
  val () = checkEq "cd dir" (S.Cd (SOME "/tmp"), S.parseLine "cd /tmp")
  val () = checkEq "cd none" (S.Cd NONE, S.parseLine "cd")
  val () = checkEq "empty -> Echo []" (S.Echo [], S.parseLine "")
  val () = checkEq "quoted arg" (S.Echo ["hello world"], S.parseLine "echo \"hello world\"")

  val () = section "external command"
  val () = checkEq "ls -l" (S.Command ("ls", ["-l"]), S.parseLine "ls -l")
  val () = checkEq "bare program" (S.Command ("pwd", []), S.parseLine "pwd")

  val () = section "pipe"
  val () = checkEq "echo | cat"
             (S.Pipe (S.Echo ["hi"], S.Command ("cat", [])), S.parseLine "echo hi | cat")

  val () = section "logical operators"
  val () = checkEq "a && b"
             (S.And (S.Command ("a", []), S.Command ("b", [])), S.parseLine "a && b")
  val () = checkEq "a || b"
             (S.Or (S.Command ("a", []), S.Command ("b", [])), S.parseLine "a || b")
  (* left-associative, equal precedence: a && b || c = (a && b) || c *)
  val () = checkEq "a && b || c assoc"
             (S.Or (S.And (S.Command ("a", []), S.Command ("b", [])), S.Command ("c", [])),
              S.parseLine "a && b || c")

  val () = section "sequence is loosest"
  val () = checkEq "echo a ; cd /"
             (S.Seq (S.Echo ["a"], S.Cd (SOME "/")), S.parseLine "echo a ; cd /")
  (* ; binds looser than && : a && b ; c = (a && b) ; c *)
  val () = checkEq "a && b ; c precedence"
             (S.Seq (S.And (S.Command ("a", []), S.Command ("b", [])), S.Command ("c", [])),
              S.parseLine "a && b ; c")

  val () = section "pipe binds tighter than &&"
  (* a | b && c = (a | b) && c *)
  val () = checkEq "a | b && c precedence"
             (S.And (S.Pipe (S.Command ("a", []), S.Command ("b", [])), S.Command ("c", [])),
              S.parseLine "a | b && c")

  fun syntax name line =
    check name ((ignore (S.parseLineStrict line); false) handle S.Syntax _ => true)
  fun cmd w = S.Command (w, [])

  val () = section "quoted operators are words"
  val () = checkEq "quoted |" (S.Echo ["|", "x"], S.parseLine "echo '|' x")
  val () = checkEq "escaped ;" (S.Echo [";"], S.parseLine "echo \\;")
  val () = checkEq "quoted && and ||" (S.Echo ["&&", "||"], S.parseLine "echo \"&&\" '||'")
  val () = checkEq "partly quoted" (S.Echo ["|"] , S.parseLine "echo ''\\|")
  val () = checkEq "beside a real one"
             (S.Pipe (S.Echo ["|"], cmd "cat"), S.parseLine "echo '|'|cat")

  val () = section "backslash in quotes"
  val () = checkStringList "single: before the closing quote"
             (["echo", "a\\", "b"], S.tokenize "echo 'a\\' b")
  val () = checkStringList "single: elsewhere" (["a\\\"\\\nb\\\\"], S.tokenize "'a\\\"\\\nb\\\\'")
  val () = checkStringList "double: kept before other characters"
             (["grep", "\\.txt$", "C:\\dir", "\\'"], S.tokenize "grep \"\\.txt$\" \"C:\\dir\" \"\\'\"")
  val () = checkStringList "double: removed before $ ` \" \\"
             (["$`\"\\"], S.tokenize "\"\\$\\`\\\"\\\\\"")

  val () = section "line continuation"
  val () = checkStringList "in a word" (["ab"], S.tokenize "a\\\nb")
  val () = checkStringList "in double quotes" (["ab"], S.tokenize "\"a\\\nb\"")
  val () = checkStringList "between words" (["a", "b"], S.tokenize "a \\\n b")
  val () = checkStringList "in an operator" (["a", "&&", "b", "||", "c"], S.tokenize "a &\\\n& b|\\\n|c")
  val () = checkStringList "alone: no word" ([], S.tokenize "\\\n")

  val () = section "incomplete lines"
  val () = syntax "unterminated double quote" "echo \"abc"
  val () = syntax "escaped closing quote" "echo \"abc\\\""
  val () = syntax "unterminated single quote" "echo 'abc"
  val () = syntax "trailing backslash" "echo abc\\"
  val () = syntax "backslash at the end of a double quote" "echo \"abc\\"
  val () = List.app (fn l => syntax ("missing command: " ^ l) l)
             ["a &&", "a ||", "a |", "&& a", "|| a", "| a", "a && && b", "a | | b",
              "a && | b", "a | && b", "; a", ";", ";;", "a ;; b", "a ; ;", "a && ;", "a ; && b"]
  val () = check "tokenizeStrict: unterminated quote"
             ((ignore (S.tokenizeStrict "a 'b"); false) handle S.Syntax _ => true)
  val () = checkEq "strict accepts a complete line"
             (S.parseLine "echo '|' x | b && c; d;", S.parseLineStrict "echo '|' x | b && c; d;")
  val () = checkStringList "tokenizeStrict accepts a complete line"
             (["a", "b c", "|", "d"], S.tokenizeStrict "a 'b c'|d")
  val () = checkEq "strict: blank line" (S.Echo [], S.parseLineStrict " ")

  val () = section "incomplete lines, lenient functions"
  val () = List.app (fn (line, toks) =>
               checkStringList ("tokenize: " ^ line) (toks, S.tokenize line))
             [("echo \"abc", ["echo", "abc"]), ("echo 'abc", ["echo", "abc"]),
              ("echo '", ["echo", ""]), ("echo abc\\", ["echo", "abc"]),
              ("a \\", ["a"]), ("echo \"abc\\", ["echo", "abc\\"])]
  val () = List.app (fn (line, expected) => checkEq ("parseLine: " ^ line) (expected, S.parseLine line))
             [("echo \"abc", S.Echo ["abc"]),
              ("a &&", S.And (cmd "a", S.Echo [])),
              ("| a", S.Pipe (S.Echo [], cmd "a")),
              ("a ;; b", S.Seq (cmd "a", cmd "b")),
              ("a ; ;", cmd "a"), (";", S.Echo []), ("; a", S.Seq (S.Echo [], cmd "a"))]

  val () = section "trailing ;"
  val () = checkEq "one trailing ;" (cmd "a", S.parseLine "a ;")
  val () = checkEq "strict: one trailing ;" (cmd "a", S.parseLineStrict "a ;")
  val () = checkEq "trailing ; after a sequence"
             (S.Seq (cmd "a", cmd "b"), S.parseLine "a; b;")
  val () = checkEq "blank line" (S.Echo [], S.parseLine " \t ")
  val () = checkEq "empty quoted word is a command" (cmd "", S.parseLine "''")

  val () = section "cd with extra arguments"
  val () = checkEq "arguments kept" (S.Command ("cd", ["a", "b"]), S.parseLine "cd a b")
in Harness.run () end end
