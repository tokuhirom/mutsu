# Supplies quit their tap, and captures and signatures read as Rakudo's

An error in a stage of a `Supply` reaches the tap as a `quit`. Building a chain
such as `Supply.from-list(1, "a").map(* + 1).batch(:elems(2))` no longer dies:
`batch`, `rotor`, `elems` and `words` tap their source once per tap, and
`encode` and `decode` run on a value when it is emitted. A `Failure` that the
callback of `map`, `grep`, `first` or `do` returns quits the tap too.
`Supply.do` runs its callback also under `.list`, `.wait`, `.Promise`, `sort`,
`elems` and `whenever`.

- `\((1, 2)).Set` holds one element, the list; `\(1, 2) == 2` compares the
  number of positionals; `+\(1, 2)` parses; `$capture{*}` answers.
- `:(--> 5)` is a signature literal, and a literal return value renders as
  `Bool::True` or `"x"`.
- `&f.cando(\(1))` accepts a value that already has the target type of
  `Int(Str) $a`.
- `Version.new("1.0.a*")` splits the `*` from what is before it.
- `.leave` on code that is not running, or on a value that is no code, is
  refused; it used to end the program without a word.
- `Block.fire_phasers` exists.
- `$promise.in(0)`, `.at`, `.start`, `.anyof` and `.allof` on a promise are
  refused, `Promise.Str` carries an id, and `Channel.elems` answers a `Failure`.
- `.toggle` ignores named arguments that it does not know.
