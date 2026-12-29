structure Sh :> SH =
struct
  datatype cmd =
      Echo of string list
    | Cd of string option
    | Command of string * string list
    | Pipe of cmd * cmd
    | And of cmd * cmd
    | Or of cmd * cmd
    | Seq of cmd * cmd

  exception Syntax of string

  (* What to do about an incomplete or malformed line. The lexer and the parser
     call `fail` where they find one and, if it returns, carry on leniently. *)
  fun strict msg = raise Syntax msg
  fun lenient (_ : string) = ()

  (* ---- tokenizer ---- *)

  datatype oper = PipeOp | AndIf | OrIf | Semi
  (* A quoted or escaped operator spelling is a Word. *)
  datatype token = Word of string | Op of oper

  fun operToString PipeOp = "|"
    | operToString AndIf = "&&"
    | operToString OrIf = "||"
    | operToString Semi = ";"

  (* A backslash-newline pair is a line continuation and disappears. *)
  fun skipJoin (#"\\" :: #"\n" :: rest) = skipJoin rest
    | skipJoin cs = cs

  (* recognize a shell operator at the head of the char list *)
  fun opAt (#"&" :: rest) =
        (case skipJoin rest of
             #"&" :: rest' => SOME (AndIf, rest')
           | _ => NONE)
    | opAt (#"|" :: rest) =
        (case skipJoin rest of
             #"|" :: rest' => SOME (OrIf, rest')
           | _ => SOME (PipeOp, rest))
    | opAt (#";" :: rest) = SOME (Semi, rest)
    | opAt _ = NONE

  (* read up to the closing single quote; every character is literal. Both
     quote readers return (chars, remaining). Without a closing quote the word
     runs to the end of the line. *)
  fun singleQuoted fail ([], acc) =
        (fail "unterminated single quote"; (List.rev acc, []))
    | singleQuoted _ (#"'" :: rest, acc) = (List.rev acc, rest)
    | singleQuoted fail (c :: rest, acc) = singleQuoted fail (rest, c :: acc)

  (* read up to the closing double quote; a backslash escapes only $ ` " \ and
     newline, and is kept before anything else. *)
  fun doubleQuoted fail ([], acc) =
        (fail "unterminated double quote"; (List.rev acc, []))
    | doubleQuoted _ (#"\"" :: rest, acc) = (List.rev acc, rest)
    | doubleQuoted fail (#"\\" :: #"\n" :: rest, acc) = doubleQuoted fail (rest, acc)
    | doubleQuoted fail (#"\\" :: c :: rest, acc) =
        if Char.contains "$`\"\\" c then doubleQuoted fail (rest, c :: acc)
        else doubleQuoted fail (c :: rest, #"\\" :: acc)
    | doubleQuoted fail (c :: rest, acc) = doubleQuoted fail (rest, c :: acc)

  (* Scan a command line into word/operator tokens. Single quotes, double
     quotes, and backslash escapes group characters into a single word. The
     operators | || && ; are emitted as standalone tokens even when adjacent to
     words (e.g. "a|b" -> a, |, b). *)
  fun lex fail s =
    let
      (* flush the current word buffer (reversed) into the token accumulator *)
      fun flush (buf, hasWord, toks) =
        if hasWord then Word (String.implode (List.rev buf)) :: toks else toks

      (* state: remaining chars, current word buffer (rev), whether a word is in
         progress (so empty quoted strings "" still count), accumulated tokens (rev) *)
      fun go ([], buf, hasWord, toks) =
            List.rev (flush (buf, hasWord, toks))
        | go (#"\\" :: #"\n" :: rest, buf, hasWord, toks) =
            go (rest, buf, hasWord, toks)
        | go (#"\\" :: c :: rest, buf, _, toks) =
            go (rest, c :: buf, true, toks)
        | go (#"\\" :: [], buf, hasWord, toks) =
            (fail "trailing backslash"; go ([], buf, hasWord, toks))
        | go (#"'" :: rest, buf, _, toks) =
            let val (inner, rest') = singleQuoted fail (rest, [])
            in go (rest', List.revAppend (inner, buf), true, toks) end
        | go (#"\"" :: rest, buf, _, toks) =
            let val (inner, rest') = doubleQuoted fail (rest, [])
            in go (rest', List.revAppend (inner, buf), true, toks) end
        | go (c :: rest, buf, hasWord, toks) =
            if Char.isSpace c then
              go (rest, [], false, flush (buf, hasWord, toks))
            else
              (case opAt (c :: rest) of
                   SOME (oper, rest') =>
                     go (rest', [], false, Op oper :: flush (buf, hasWord, toks))
                 | NONE => go (rest, c :: buf, true, toks))
    in
      go (String.explode s, [], false, [])
    end

  fun tokenizeWith fail s =
    List.map (fn Word w => w | Op oper => operToString oper) (lex fail s)

  val tokenize = tokenizeWith lenient
  val tokenizeStrict = tokenizeWith strict

  (* ---- parser ---- *)

  (* a simple command is a run of words between operators *)
  fun simpleCmd fail toks =
    case List.mapPartial (fn Word w => SOME w | Op _ => NONE) toks of
        [] => (fail "missing command"; Echo [])
      | "echo" :: args => Echo args
      | "cd" :: [] => Cd NONE
      | "cd" :: dir :: [] => Cd (SOME dir)
      | prog :: args => Command (prog, args)

  (* split a token list at the LAST occurrence of one of `ops`, used so that
     left-associative operators fold correctly (parse the left side
     recursively, the right side as the next-tighter level). *)
  fun lastIndexOf (ops, toks) =
    let fun go (_, [], best) = best
          | go (i, t :: rest, best) =
              go (i + 1, rest, if List.exists (fn oper => Op oper = t) ops then SOME i else best)
    in go (0, toks, NONE) end

  fun take (xs, 0) = []
    | take ([], _) = []
    | take (x :: xs, n) = x :: take (xs, n - 1)
  fun drop (xs, 0) = xs
    | drop ([], _) = []
    | drop (_ :: xs, n) = drop (xs, n - 1)

  fun parseSeq fail toks =
    case lastIndexOf ([Semi], toks) of
        SOME i =>
          let val left = take (toks, i)
              val right = drop (toks, i + 1)
          in
            if List.null right then (fail "missing command"; parseSeq fail left)
            else Seq (parseSeq fail left, parseAndOr fail right)
          end
      | NONE => parseAndOr fail toks

  and parseAndOr fail toks =
    case lastIndexOf ([AndIf, OrIf], toks) of
        SOME i =>
          let val op' = List.nth (toks, i)
              val left = take (toks, i)
              val right = drop (toks, i + 1)
              val l = parseAndOr fail left
              val r = parsePipe fail right
          in if op' = Op AndIf then And (l, r) else Or (l, r) end
      | NONE => parsePipe fail toks

  and parsePipe fail toks =
    case lastIndexOf ([PipeOp], toks) of
        SOME i =>
          let val left = take (toks, i)
              val right = drop (toks, i + 1)
          in Pipe (parsePipe fail left, simpleCmd fail right) end
      | NONE => simpleCmd fail toks

  fun parseLineWith fail s =
    case lex fail s of
        [] => Echo []
      | toks =>
          (* one trailing `;` is allowed *)
          if List.last toks = Op Semi
          then parseSeq fail (List.take (toks, List.length toks - 1))
          else parseSeq fail toks

  val parseLine = parseLineWith lenient
  val parseLineStrict = parseLineWith strict
end
