signature SH =
sig
  (* A parsed command line. Built-ins `echo`/`cd`, pipelines (`|`), logical
     `&&`/`||`, and `;` sequencing. Arbitrary external commands are captured as
     `Echo`-like word lists via `Command`. *)
  datatype cmd =
      Echo of string list             (* echo <args...>                 *)
    | Cd of string option             (* cd [dir]                       *)
    | Command of string * string list (* external: program + args       *)
    | Pipe of cmd * cmd               (* left | right                   *)
    | And of cmd * cmd                (* left && right                  *)
    | Or of cmd * cmd                 (* left || right                  *)
    | Seq of cmd * cmd                (* left ; right                   *)

  (* The line is incomplete or malformed; the argument says why. Raised only by
     the two `Strict` functions. *)
  exception Syntax of string

  (* `tokenize s` splits a command line into words and operator tokens,
     honoring single quotes ('...'), double quotes ("..."), and backslash
     escapes. Within single quotes every character is literal; within double
     quotes a backslash escapes only $ ` " \ and newline. An escaped newline is
     removed. Operators (| || && ;) are returned as their literal strings, so a
     quoted operator looks the same here; `parseLine` tells them apart.
     Never fails: an unterminated quote ends with the line, and a trailing
     backslash outside quotes is dropped. *)
  val tokenize : string -> string list

  (* The same, but raises Syntax on an unterminated quote or a trailing
     backslash. *)
  val tokenizeStrict : string -> string list

  (* `parseLine s` parses a command line into a `cmd`. Precedence (loosest
     first): `;`, then `&&`/`||` (left-associative, equal precedence), then `|`.
     An empty line parses to `Echo []`. `cd` with more than one argument is a
     `Command`. Never fails: it accepts what `tokenize` accepts, and a command
     missing beside an operator is `Echo []`, except that an empty one after `;`
     is skipped. *)
  val parseLine : string -> cmd

  (* The same, but raises Syntax where `tokenizeStrict` does, and when a command
     is missing beside an operator; a single `;` at the end of the line is
     allowed. Use it to avoid running a truncated line. *)
  val parseLineStrict : string -> cmd
end
