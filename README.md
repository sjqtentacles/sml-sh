# sml-sh

[![CI](https://github.com/sjqtentacles/sml-sh/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-sh/actions/workflows/ci.yml)

A small POSIX-ish shell **line parser** for Standard ML. Turns a command line
into a command AST covering the `echo`/`cd` built-ins, external commands,
pipelines (`|`), logical `&&`/`||`, and `;` sequencing, with a tokenizer that
honors single/double quotes and backslash escapes.

## API

```sml
datatype cmd =
    Echo of string list
  | Cd of string option
  | Command of string * string list
  | Pipe of cmd * cmd
  | And of cmd * cmd
  | Or of cmd * cmd
  | Seq of cmd * cmd

exception Syntax of string

val tokenize        : string -> string list
val tokenizeStrict  : string -> string list
val parseLine       : string -> cmd
val parseLineStrict : string -> cmd
```

### Tokenizing

```sml
Sh.tokenize "echo \"hello world\""   (* ["echo", "hello world"]  *)
Sh.tokenize "a 'b c' d"              (* ["a", "b c", "d"]        *)
Sh.tokenize "a|b && c"               (* ["a", "|", "b", "&&", "c"] *)
```

### Parsing

```sml
Sh.parseLine "echo hello world"   (* Echo ["hello", "world"]                         *)
Sh.parseLine "cd /tmp"            (* Cd (SOME "/tmp")                                *)
Sh.parseLine "ls -l"             (* Command ("ls", ["-l"])                          *)
Sh.parseLine "echo hi | cat"      (* Pipe (Echo ["hi"], Command ("cat", []))         *)
Sh.parseLine "a && b || c"        (* Or (And (..a.., ..b..), ..c..)                  *)
Sh.parseLine "echo a ; cd /"      (* Seq (Echo ["a"], Cd (SOME "/"))                 *)
```

Operator precedence, loosest first: `;`, then `&&`/`||` (left-associative, equal
precedence), then `|` (tightest).

`tokenize` and `parseLine` accept every line: an unterminated quote ends with
the line, a trailing backslash is dropped, and a missing command (`a &&`, `| a`)
is `Echo []`, or skipped after a `;` (`a ;; b`). `tokenizeStrict` and
`parseLineStrict` raise `Syntax` for these instead. One trailing `;` is always
allowed.

## Scope and limitations

- Built-ins recognized are `echo` and `cd`; every other leading word becomes an
  external `Command (prog, args)`. Redirections (`>`, `<`, `>>`), subshells
  (`(...)`), background `&`, and here-docs are not parsed.
- Quoting handles `'...'`, `"..."`, and `\` escapes, but there is no variable
  (`$VAR`) expansion, command substitution, or globbing (see `sml-shglob` /
  `sml-glob`).
- A parser only — it produces an AST and does not execute anything.

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-sh
smlpkg sync
```

Reference from your `.mlb`:

```
lib/github.com/sjqtentacles/sml-sh/sh.mlb
```

## Building and testing

```sh
make test        # MLton
make test-poly   # Poly/ML
make all-tests   # both
make clean
```

## Example

`make example` builds and runs [`examples/demo.sml`](examples/demo.sml), which
tokenizes and parses a handful of sample command lines exercising pipes,
`&&`/`||`, `;`, and `cd` (output is byte-identical under MLton and Poly/ML):

```
Tokenizing:
  echo hello 'quoted arg' world
    -> [echo, hello, quoted arg, world]
  ls -la | grep foo && echo ok
    -> [ls, -la, |, grep, foo, &&, echo, ok]

Parsing:
  cd /tmp; ls | grep txt
    -> (Cd /tmp ; (Command ls | Command grep txt))
  make test && make example || echo failed
    -> ((Command make test && Command make example) || Echo failed)
  echo one; echo two; echo three
    -> ((Echo one ; Echo two) ; Echo three)
```

## Project layout

```
sml.pkg
Makefile
lib/github.com/sjqtentacles/sml-sh/
  sh.sig
  sh.sml       quote-aware tokenizer + pipe/&&/||/; parser
  sh.mlb
test/
  test.sml     tokenize, quotes, builtins, pipe, &&/||, precedence
```

## License

MIT. See [LICENSE](LICENSE).
