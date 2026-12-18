# `mutsu::embed`: `eval`, an output callback and standard input

The embedding API gains what a REPL-like host needs (ADR-20336 slice 1, the groundwork for a
C ABI):

```rust
use mutsu::embed::{Raku, RakuValue};

let mut raku = Raku::builder()
    .output(|text, is_err| if is_err { eprint!("{text}") } else { print!("{text}") })
    .build();
assert_eq!(raku.eval("my $x = 41")?, RakuValue::Int(41));
assert_eq!(raku.eval("$x + 1")?, RakuValue::Int(42));
raku.set_input("one\ntwo\n");
raku.run("say get")?; // one
```

- `Raku::eval` evaluates code in the interpreter's mainline scope, as the REPL does, and
  returns the value of its last statement. Declarations persist into later evaluations, runs
  and calls.
- `RakuBuilder::output` hands every write to a callback as it happens, with a flag for `$*ERR`.
  Output of Raku threads reaches it on the interpreter's own thread. Warnings that used to go
  straight to the process's stderr go to the callback too.
- `Raku::set_input` makes `$*IN` read the given text and then reach end of file, instead of
  the process's standard input.
- `Raku::raku` renders a `RakuValue` as the interpreter's `.raku` does, and
  `Raku::set_program_name` sets `$*PROGRAM-NAME` for what runs next.
