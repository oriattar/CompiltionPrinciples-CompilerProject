# Scheme → x86-64 compiler (Compiler Construction coursework)

A Scheme compiler written in OCaml that emits NASM assembly. The course supplies almost all of it; the
coursework is to fill in the `raise (X_not_yet_implemented "...")` blanks in `compiler/compiler.ml`.
The assignment text is `compiler/hw23project.pdf` (Hebrew), including expected outputs for each part.

| Tag in the code | Part | What is missing |
|---|---|---|
| `"hw2"` | Assignment 2 | `Semantic_Analysis`: lexical addressing, tail-call annotation |
| `"hw3"` | Assignment 3 | `Code_Generation.add_sub_constants`: constants table |
| `"final proj"` | Final project | `Code_Generation.code_gen`: sequences, free-variable set/define, boxes, non-tail application |

Find what remains with `grep -n X_not_yet_implemented compiler/compiler.ml`. The two
`"Support local definitions"` cases and the fallback in `sexpr_of_expr'` are not part of the assignment.

## Status (2026-12-26)

- **Assignment 2: done.** All `"hw2"` blanks are filled in, `compiler.ml` loads, and the output matches
  both examples in the PDF.
- **Assignment 3: done.** `add_sub_constants` is filled in and all three PDF examples match.
- **Final project: done.** All seven blanks are filled in, and 38 test programs pass with `init.scm` on or off.
- **Changed supplied code:** `set!` on a `Bound` variable now returns `sob_void` (it used to print an extra value).
- **Left to do:** ask the staff where `makefile` goes, write `readme.txt`,
  build the zip and test it unpacked. Optional: compare the functions in `list-of-functions.text` with Chez.
- Named `let` is not supported by the supplied parser; use `letrec` in tests.

## How we work

The student writes the code. Explain what each blank needs, give hints and small examples, then review
their attempt. Don't fill in the blanks in `compiler.ml` unless asked. When reviewing:

- Read the saved file first; if the code looks unchanged, it may not have been saved.
- Test in a scratch copy, not in the project. Patch small errors there to see whether more are hiding behind them.
- Explain OCaml errors in plain words, with the line number and the expected result.

## Running

Run everything from `compiler/`; the `#use` directives, `init.scm`, the `.asm` files and `testing/makefile`
are all opened by relative path. There is no dune project: code is loaded into the toplevel.

```
cd compiler
utop                        # or: ocaml
# #use "compiler.ml";;
```

Entry points, by stage:

- `read "..."` → `sexpr`
- `parse "..."` → `expr`
- `sem "..."` → `expr'` (check hw2 here)
- `Code_Generation.make_constants_table [sem "..."]` (check hw3 here; first set
  `Code_Generation.include_global_bindings_table := false` to leave out the primitives' names)
- `test "..."` compiles, assembles, links and runs, via `testing/goo.asm` and `testing/goo` (needs everything)

`string_of_expr` and `string_of_expr'` print ASTs back as Scheme. `Code_Generation.do_not_use_init_file ()`
skips `init.scm`, giving much smaller assembly, but then only the assembly primitives exist (no `+`, `list`, `map`...).

There is no automated test suite. Compare against the examples in the PDF, and check ordinary Scheme
behaviour against Chez (`scheme`). `gdb` is available for the generated binary; `(break)` is a primitive
for stopping in it, and `(frame)` prints the current frame.

## Pipeline

`compiler.ml`, in order: `Reader` → `Tag_Parser` → `Semantic_Analysis` → `Code_Generation`.

- **Semantic analysis** runs `annotate_lexical_address`, then `annotate_tail_calls`, then `auto_box`.
- **Output assembly** is `prologue-1.asm` + constants table + free-variable table + `prologue-2.asm` +
  primitive bindings + generated code + `epilogue.asm` (the runtime: primitives, printer, errors, `malloc`).
- **Library**: `init.scm` is prepended to the user's source, so it goes through the compiler on every `test`.
  A bug in one construct can therefore break every program, even `(+ 2 3)`.
- `pc.ml` is the parser-combinator library used by the reader.
- `problems.ml` (exam-question generator) and `visualization.ml` (AST graphs, with the author's hard-coded
  paths) load `compiler.ml` but are not part of the compiler.

## Code-generation conventions

- Every expression leaves its result, a pointer to a Scheme object, in `rax`. Expressions evaluated for
  effect (`set!`, `define`) should return `sob_void`.
- Objects are a 1-byte type tag followed by unaligned data, so fields are at `+1`, `+9`. Use the `SOB_*` macros.
- Only `#f` is false: compare `rax` with the address `sob_boolean_false`.
- `sob_void`, `sob_nil`, `sob_boolean_false`, `sob_boolean_true`, `sob_char_nul` are fixed offsets 0–4 into
  `L_constants`, so the first five entries of the constants table must keep their order. A constant's parts
  must come before it in the table.
- Frame, from `rbp`: old `rbp`, return address, `ENV`, `COUNT`, then `PARAM(0)`, `PARAM(1)`, ...
  Arguments are pushed last to first, then the count, then the closure's environment.
- **The callee removes the frame** (`ret AND_KILL_FRAME(n)`), so callers must not clean up arguments.
  This is needed because tail calls and optional-argument lambdas change the frame size.
- In `run params env`, `params` is the parameter count of the enclosing lambda and `env` is the environment depth.
- Scheme procedures and primitives clobber registers freely. Keep live values on the stack across calls.
- `malloc` is the runtime's own, not libc's: size in `rdi`, result in `rax`, other registers preserved.
  It never frees (1 GB arena, no GC).
- Calls to C functions need an aligned stack: wrap them in `ENTER` / `LEAVE`.
- Create labels with the `make_make_label` generators.

To add an assembly primitive, write `L_code_ptr_*` in `epilogue.asm` and add it to `global_bindings_table`.

## Rules from the assignment

- Extra output counts as wrong output: leave no debug or trace printing behind.
- The course style is functional; avoid side effects outside writing the assembly file.
- Do not use code from other students, previous years, or the internet.
- There is one submission, when all three parts are finished. The `CODE_GENERATION` signature has been restored for it;
  if you comment it out to inspect the constants table, put it back.
- Submit `<id>_<id>.zip` (or `<id>.zip`) that unpacks to a `compiler/` directory with `pc.ml`, `compiler.ml`,
  `prologue-1.asm`, `prologue-2.asm`, `epilogue.asm`, `init.scm`, `makefile` and `readme.txt` (names and IDs).
  `readme.txt` does not exist yet. The PDF lists `makefile` directly under `compiler/`, but `compiler.ml`
  runs `testing/makefile`; confirm the expected location with the course staff.
