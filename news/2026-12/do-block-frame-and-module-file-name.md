# Backtraces take rakudo's shape: a `do` block frame, and `(Module)` file names

Rakuish's REPL replays an error's backtrace and counts its lines, so its
`t/82-errors-recall.t` pins rakudo's backtrace shape exactly. Three
differences remained (#19244). All three are fixed, and the file passes all
88 tests (it was 87/88, an accepted divergence that is now removed).

- **A `do { ... }` block is a callframe.** A `do` written in the source now
  pushes an anonymous block frame while it runs, as a statement bare block
  already did. A backtrace taken inside it shows the block at the throw's
  line, above the routine's frame at the line the block started on. A
  desugared `Expr::DoBlock`, such as a parenthesised statement group, pushes
  none. The frame is dropped however the block is left: `return`, `last`, or
  a throw. Measured on a debug build, a loop of 300 000 bare `do { $_ + 1 }`
  runs about 28% slower (1.42 s → 1.85 s). A `do` that does any work hides
  most of that.
- **A module's file is spelled with its name.** By the maintainer's decision,
  mutsu follows rakudo here. Wherever Raku code sees a module's file, it reads
  `"/abs/lib/Foo/Bar.rakumod (Foo::Bar)"`: in `$?FILE`, in a frame's `.file`,
  and in the backtrace text. Internally the module is still identified by its
  plain path; the name is applied when a file name is handed out
  (`module_display_files`).
- **Code an `EVAL` runs is in the `EVAL`'s unit.** A frame pushed while an
  `EVAL` was running inside a module routine was filed under the module's
  file. It is now filed under `EVAL_<n>`, so the REPL's "cell N, line M"
  location is right again.
