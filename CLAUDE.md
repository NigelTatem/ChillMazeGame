# CLAUDE.md 

## Code conventions

Every file in this project follows these. 

### Documentation

- Every lib needs docs
- Every module needs a comment
- All mli needs `(** doc *)`
- No useless comments (e.g., "adds numbers")
- Show examples
- Say how it fits with other modules
- Doc comments immediately after: `field : type (** doc *)`
- Use `[code]` and `{[blocks]}` in docs
- Use `{!Module.foo}` for links in docs
- Look at odoc output
- `(*_ *)`: ignored by doc tools

### Naming

- Short scope = short name
- Bools: `is_foo` not `check_foo`
- Can raise? End with `_exn`
- Grabs/frees stuff? Start with `with_`
- `with_`: try/finally pattern
- American English only
- `snake_case` not `camelCase`
- `_`: unused only
- `unsafe`: can segfault. Name it `unchecked` otherwise
- No negative bools (e.g., `dont_foo`)
- Name constants
- Break constants into pieces
- Type params: `'a 'b` unless special (`'ok 'err`, `'k 'v` for maps)

### Printing

- `[%string "x is %{x}"]` not `sprintf`
- Always use `sprintf !` for `ppx_custom_printf`
- Always derive `sexp_of`
- `[%message]` > `[%sexp]` for humans

### Testing

- Make readable
- Use expect tests
- Tests in separate dir
- Test-only stuff in `For_testing`
- Some inline tests just demonstrate
- Test files are named `test_<module>.ml` and live in `lib/<x>/test/` or
  `app/<x>/test/`.
- Tests are `let%expect_test "<name>" = ...` with `[%expect {| ... |}]`
  blocks. `let%test` is fine for property-style boolean checks; `let%test_unit`
  for tests without expected output. Look at `lib/order_book/test/` for the
  primary pattern.
- When updating expect output, run `dune runtest --auto-promote` — but
  **read the diff first**. A surprising diff is a real signal.

### Interfaces

- Most modules have `type t`
- Most types are called `t`
- Args: `?optional`, `t`, positional, `~labeled`
- Label unclear args
- Optional args bad (except big APIs/tests)
- No new infix ops
- No `helpers.ml`
- Avoid functors (use first-class modules)

### Managing namespaces

- Only open if made for opening (`Let_syntax`, `O`, `Composition_infix`)
- Open `Async` consistently in lib (avoids interleaved print buffers)
- Use `O` for infix (or prefix ops if no `O`)
- `_intf.ml` for shared types
- Make top-level lib module
- Small lib = one module
- Sometimes export nothing
- Don't alias modules (if must: keep name same)
- Imports: choose per-file OR per-library consistently

### Style preferences

- Short match first
- Match > if
- No `else ()`
- No `let...and...` (except monads)
- Type annotations > module paths
- Module paths OK for: polymorphic functions or far from type annotation
- No `M.{ ... }` for records (incompatible with `[@@deriving fields ~getters]`)
- Normal variants > poly variants
- `f();` not `let () = f()`
- Pass `[%here]` when function takes `Source_code_position.t`
- `^/` for paths
- `Time_ns` > `Time_float`
- `flag_optional_with_default_doc_sexp`
- Inline complex helpers
- `Staged.t`: think before apply
- Sexp changes if variant type changes
- **`when` + mutable fields: segfault!** Simple conditions only
- No hardcoded values 
- No non-abstract types (for any type you create it should be a type t in a module)
- Shoot for good modularity so that code is easily readable

### Avoiding error-prone idioms

- No `| _ ->` when matching on variants
- Write types on ignored stuff (except record fields, labeled args, variant args)
- Use returned values
- No polymorphic compare
- Use `as` patterns for poly variants: `` (`A | `B) as mode -> mode ``

### Error handling

- Explicit error types
- No `exception` in interfaces
- Raise: `_exn` only
- Make `ok_exn` visible
- `with_`: get/free resource
- Don't eat user exceptions (use `Monitor.protect`)
- Check human input (`sexp`/`json`)
- Machine formats (`bin_io`): no validation needed
- Get ALL errors
- Add context
- For library-internal precondition violations: `raise_s [%message "..." (x : T.t)]`.
- For fallible operations exposed at module boundaries (especially RPCs):
  return `'a Or_error.t`, build errors with `Or_error.error_s [%message ...]`.
- Do not use `Result.t` directly when `Or_error.t` will do — match the rest
  of the codebase.

### Monads

- `let%bind` > `>>=`
- One `Let_syntax` per scope (or use `let%bind.Module`)
- No pointless monads
- `;` before `return ()`
- `don't_wait_for` > `upon` (easier evolution)


## A note on this file

This `CLAUDE.md` is part of the project. If you discover the conventions
above are wrong, stale, or incomplete in a way that affects your
suggestions let me know i will update it. 