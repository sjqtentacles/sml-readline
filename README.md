# sml-readline

[![CI](https://github.com/sjqtentacles/sml-readline/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-readline/actions/workflows/ci.yml)

A **pure, deterministic line-editor state machine** in Standard ML — the
reusable heart of an interactive line editor (think the read-line core of a
future "utop for SML" REPL frontend).

This library decides **what** should happen as the user edits a line; it never
touches the terminal. There is **no FFI, no termios, no threads and no clock**:
`step`, `render` and `decode` are ordinary total functions over immutable
values, so the entire editor is unit-testable and reproducible — same keys in,
same line out, on every run and on every compiler.

> **Scope.** The raw-mode terminal driver — putting the tty into raw mode,
> reading bytes, and painting the screen with ANSI — is *intentionally out of
> scope here*. That impure layer belongs to a later Poly/ML-backed tool
> (`smltop`). This repo is the dependency-free, deterministic core it will sit
> on top of. The split is clean:
>
> - **this library** maps abstract `key` events to buffer / cursor / history
>   transitions and returns the `action` the shell should perform;
> - the **future driver** runs the read → `decode` → `step` → `render` → paint
>   loop and performs the I/O.

Verified on **MLton** (`make test`) and **Poly/ML** (`make test-poly`); the
suite produces byte-for-byte identical output across both compilers
(193 deterministic checks).

## API

```sml
signature READLINE =
sig
  (* Abstract key events (emacs-style control bindings + arrows/meta). *)
  datatype key =
      Char of char
    | Enter | Backspace | Delete
    | Left | Right | Up | Down | Home | End | Tab
    | CtrlA | CtrlE | CtrlK | CtrlU | CtrlW | CtrlY | CtrlL
    | CtrlC | CtrlD | CtrlR
    | Alt of char

  (* What the impure shell should DO after a step. *)
  datatype action = Redraw | Submit of string | Cancel | Eof | Bell | Noop

  (* Pure completion hook, injected into the state. *)
  type completer = string * int -> {replacement:string, candidates:string list}
  val noCompleter : completer

  type state
  val init     : {prompt:string, history:string list} -> state
  val initWith : {prompt:string, history:string list, completer:completer} -> state

  val buffer    : state -> string
  val cursor    : state -> int
  val prompt    : state -> string
  val history   : state -> string list
  val killRing  : state -> string
  val searching : state -> bool

  (* The pure transition: one key -> next state + action. *)
  val step   : state -> key -> state * action

  (* Pure view model: the full visible line + cursor column. *)
  val render : state -> {text:string, cursor:int}

  (* Pure ANSI / escape decoder. Returns recognised keys plus any trailing
     bytes of an *incomplete* sequence to carry into the next read. *)
  val decode : string -> key list * string

  (* Streaming variant of the decoder (byte at a time). *)
  type decoder
  val decoder : decoder
  val feed    : decoder -> char -> decoder * key list
  val pending : decoder -> string
end
```

### The editing model

`step` is a total function `state -> key -> state * action`. Highlights:

| Key(s)                         | Effect                                            |
| ------------------------------ | ------------------------------------------------- |
| `Char c`                       | insert `c` at the cursor                          |
| `Left` / `Right`               | move one character                                |
| `Home` / `CtrlA`               | move to start of line                             |
| `End` / `CtrlE`                | move to end of line                               |
| `Backspace` / `Delete`         | delete before / under the cursor                  |
| `CtrlK` / `CtrlU`              | kill to end / to start (into the kill ring)       |
| `CtrlW`                        | kill the previous word                            |
| `CtrlY`                        | yank (paste) the kill ring                         |
| `Alt #"b"` / `Alt #"f"`        | move backward / forward one word                  |
| `Alt #"d"`                     | kill the next word                                |
| `Up` / `Down`                  | recall older / newer history (preserving a draft) |
| `Tab`                          | complete via the injected `completer`             |
| `CtrlR`                        | reverse incremental history search                |
| `Enter`                        | `Submit` the current line (and record it)         |
| `CtrlC`                        | `Cancel` the line                                 |
| `CtrlD` on empty               | `Eof`                                             |
| `CtrlL`                        | `Redraw` (clear screen)                           |

History recall and submission are handled *inside* `step`, so a round-trip of
submits followed by `Up`/`Down` works purely, with no help from the shell.

### The ANSI decoder

`decode` turns a raw byte stream into `key` events and is the other half a
terminal driver needs. It understands CSI (`ESC [ …`) and SS3 (`ESC O …`)
cursor sequences, `~`-terminated function-key codes, DEL/`0x7f`, the C0 control
bytes, and meta (`ESC x → Alt x`). Bytes ≥ 128 pass through as `Char`, so UTF-8
text survives byte by byte. Sequences are consumed whole: ones with no `key`
(function keys, SGR mouse reports, terminal replies) are dropped, and modifiers are
ignored (Ctrl-Right decodes as `Right`). Crucially it returns any **partial** trailing
sequence so a reader can stitch it onto the next chunk:

```sml
Readline.decode "\^[[D"          (* ([Left], "")               *)
Readline.decode "\^[[3~"         (* ([Delete], "")             *)
Readline.decode "abc"            (* ([Char #"a", Char #"b", Char #"c"], "") *)
Readline.decode "a\^[["          (* ([Char #"a"], "\^[[")  <- 2 bytes held *)
```

## Example

[`examples/demo.sml`](examples/demo.sml) drives scripted key sequences through
`step` and prints the resulting line + actions — no real terminal needed. Run
it with `make example`:

```
== edit: insert, C-a, C-w, C-y ==
  key Char #"o"     [Redraw]     |sml> hello|  (cursor col 10)
  ...
  key CtrlW         [Redraw]     |sml> hello |  (cursor col 11)
  key CtrlY         [Redraw]     |sml> hello world|  (cursor col 16)
  key CtrlA         [Redraw]     |sml> hello world|  (cursor col 5)
  key Char #">"     [Redraw]     |sml> >hello world|  (cursor col 6)

== complete: type 'echo co' then Tab ==
  key Tab           [Redraw]     |sml> echo console|  (cursor col 17)

== history: submit two lines, recall with Up/Down ==
  key Enter         [Submit "let x = 1"] |sml> |  (cursor col 5)
  key Enter         [Submit "let y = 2"] |sml> |  (cursor col 5)
  key Up            [Redraw]     |sml> let y = 2|  (cursor col 14)
  key Up            [Redraw]     |sml> let x = 1|  (cursor col 14)
  key Down          [Redraw]     |sml> let y = 2|  (cursor col 14)

== decode: raw "ab ESC[D ESC[3~ ESC[" ==
  keys     = [Char #"a", Char #"b", Left, Delete]
  leftover = 2 byte(s) held for the next read
```

## Build & test

Requires [MLton](http://mlton.org/) and/or [Poly/ML](https://polyml.org/).

```sh
make test        # build + run the suite under MLton
make test-poly   # run the suite under Poly/ML
make all-tests   # both
make example     # build + run the demo
make clean
```

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-readline
smlpkg sync
```

Reference `lib/github.com/sjqtentacles/sml-readline/readline.mlb` from your own
`.mlb` (MLton / MLKit), or feed `sources.mlb` to `tools/polybuild` (Poly/ML).

## Layout

```
sml.pkg                                          smlpkg manifest
Makefile                                         MLton + Poly/ML targets
.github/workflows/ci.yml                         CI: MLton + Poly/ML
lib/github.com/sjqtentacles/sml-readline/
  readline.sig     line-editor signature
  readline.sml     state machine + ANSI decoder (pure, no FFI)
  sources.mlb      ordered source list
  readline.mlb     public basis
examples/
  demo.sml         scripted key sequences through `step`
test/
  harness.sml      shared assertion harness
  test.sml         193-check suite (editing, history, completion, decoder)
  entry.sml / main.sml
tools/polybuild    Poly/ML build wrapper
```

## Tests

193 deterministic checks covering insertion and cursor motion, `Backspace`/
`Delete`, the kill-ring (`CtrlK`/`CtrlU`/`CtrlW` + `CtrlY` yank round-trip),
word motion (`Alt-b`/`Alt-f`), history recall across multiple submits, the
completion hook, reverse incremental search, the `render` view model, and an
extensive ANSI-decoder vector set (cursor/SS3/function keys, control bytes,
mixed streams, and partial-sequence handling). Run `make all-tests` to verify
identical output under both compilers.

## Roadmap

This is the **pure core**. The natural next step is `smltop`: a Poly/ML tool
that puts the terminal in raw mode, reads bytes → `decode` → `step` → `render`,
and paints with ANSI — plus a real SML completer (e.g. backed by
[`sml-fuzzy`](https://github.com/sjqtentacles/sml-fuzzy)). None of that impure
machinery affects this library; it stays dependency-free and deterministic.

## License

MIT. See [LICENSE](LICENSE).
