# A method call site builds its literal named arguments' Pairs itself

`Dog.new(name => "Rex", legs => $i * 2)` compiled every named argument to a
`MakeNamedArg` op: an interpreted op (the JIT calls back into the interpreter
for it) that popped the key and the value, checked the value for a variable
to capture and pushed a fresh heap `Pair`. A sub call already avoided that:
`CallFuncNamed` compiles only the value and records `(position, key)` in a
`NamedArgsSpec`.

A `CallMethodMut` site now does the same for a named argument with a literal
key whose value is a literal, an infix expression or a string interpolation
(`named_spec_idx`). The site builds the Pairs in place at its entry, before
any lane reads the arguments, so every callee still sees the Pairs a
`MakeNamedArg` would have built; the key is the spec's `Str` constant, shared
with the Pair rather than copied. A variable value keeps the in-band op,
whose Pair captures the variable's container (eagerly, or lazily at the
site, #19384). `CallFuncNamed`'s fallback shares the key constant the same
way instead of copying the key string per argument.

Callgrind, `BENCH_DET=1`, profiling build, against `main` at 6fbeaf4f:

| benchmark | before | after | |
| --- | ---: | ---: | ---: |
| `bench-class` | 415,244,209 | 406,397,032 | -2.1% |
| `method-call` | 230,488,520 | 227,903,546 | -1.1% |
| `bench-ctor` | 346,341,281 | 343,295,759 | -0.9% |
| `Dog.new(name => "Rex", legs => $i, breed => "Lab")` x 40,000 | 663,560,077 | 637,387,347 | -3.9% |

That is ~220 instructions per named argument. The Pairs themselves are still
built; the site's spec is what lets a lane that binds by key (the
construction kernel, the binders) take the values without building them,
which is the next step.
