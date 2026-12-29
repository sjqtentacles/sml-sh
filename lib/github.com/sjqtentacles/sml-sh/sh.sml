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
     quote readers return (chars, remaining). *)
  fun singleQuoted ([], _) = raise Syntax "unterminated single quote"
    | singleQuoted (#"'" :: rest, acc) = (List.rev acc, rest)
    | singleQuoted (c :: rest, acc) = singleQuoted (rest, c :: acc)

  (* read up to the closing double quote; a backslash escapes only $ ` " \ and
     newline, and is kept before anything else. *)
  fun doubleQuoted ([], _) = raise Syntax "unterminated double quote"
    | doubleQuoted (#"\"" :: rest, acc) = (List.rev acc, rest)
    | doubleQuoted (#"\\" :: #"\n" :: rest, acc) = doubleQuoted (rest, acc)
    | doubleQuoted (#"\\" :: c :: rest, acc) =
        if Char.contains "$`\"\\" c then doubleQuoted (rest, c :: acc)
        else doubleQuoted (c :: rest, #"\\" :: acc)
    | doubleQuoted (c :: rest, acc) = doubleQuoted (rest, c :: acc)

  (* Scan a command line into word/operator tokens. Single quotes, double
     quotes, and backslash escapes group characters into a single word. The
     operators | || && ; are emitted as standalone tokens even when adjacent to
     words (e.g. "a|b" -> a, |, b). *)
  fun lex s =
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
        | go (#"\\" :: [], _, _, _) = raise Syntax "trailing backslash"
        | go (#"'" :: rest, buf, _, toks) =
            let val (inner, rest') = singleQuoted (rest, [])
            in go (rest', List.revAppend (inner, buf), true, toks) end
        | go (#"\"" :: rest, buf, _, toks) =
            let val (inner, rest') = doubleQuoted (rest, [])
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

  fun tokenize s =
    List.map (fn Word w => w | Op oper => operToString oper) (lex s)

  (* ---- parser ---- *)

  (* a simple command is a run of words between operators *)
  fun simpleCmd toks =
    case List.mapPartial (fn Word w => SOME w | Op _ => NONE) toks of
        [] => raise Syntax "missing command"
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

  fun parseSeq toks =
    case lastIndexOf ([Semi], toks) of
        SOME i =>
          let val left = take (toks, i)
              val right = drop (toks, i + 1)
          in Seq (parseSeq left, parseAndOr right) end
      | NONE => parseAndOr toks

  and parseAndOr toks =
    case lastIndexOf ([AndIf, OrIf], toks) of
        SOME i =>
          let val op' = List.nth (toks, i)
              val left = take (toks, i)
              val right = drop (toks, i + 1)
              val l = parseAndOr left
              val r = parsePipe right
          in if op' = Op AndIf then And (l, r) else Or (l, r) end
      | NONE => parsePipe toks

  and parsePipe toks =
    case lastIndexOf ([PipeOp], toks) of
        SOME i =>
          let val left = take (toks, i)
              val right = drop (toks, i + 1)
          in Pipe (parsePipe left, simpleCmd right) end
      | NONE => simpleCmd toks

  fun parseLine s =
    case lex s of
        [] => Echo []
      | toks =>
          (* one trailing `;` is allowed *)
          if List.last toks = Op Semi
          then parseSeq (List.take (toks, List.length toks - 1))
          else parseSeq toks
end
