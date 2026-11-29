# `Dog.new(name => "Rex", legs => $i)` constructs without building Pairs

Since #19521 a method call site passes a literal-keyed named argument whose
value is a literal, an infix expression or a string interpolation
out-of-band: the value alone is on the stack and `(position, key)` is in the
site's `NamedArgsSpec`. The site still built the Pairs at its entry, because
every lane behind it read named arguments as Pairs.

Two steps finish the job for construction:

- A `CallMethodMut` site whose every argument is out-of-band, calling `.new`
  on a type object, first asks the construction lane's Pair-free entry
  (`try_ctor_lane_kv`, #19553) with the spec's keys and the values. The lane
  answers only for a class it already holds whose construction the
  construction kernel expresses (no `BUILD`/`TWEAK`, no value the kernel
  refuses); then the call is the construction, and no Pair is allocated or
  dropped. Otherwise nothing has changed and the site builds the Pairs.
- A variable value travels out-of-band too: a lexical scalar or the topic
  whose argument already travelled lazily (#19384, #19529) carries its
  `WrapVarRef` operands in the spec entry, and a readonly parameter
  (`for 1..N -> $i { Dog.new(legs => $i) }`) carries a `readonly` flag. The
  construction lane takes each variable's current value under the lazy
  route's own class gate; every other route builds exactly the Pair
  `MakeNamedArg` built -- the lazy `VarRef` Pair, which the site resolves as
  before, or the readonly binding container.

Callgrind, `BENCH_DET=1`, each step against its own parent commit:

| benchmark | before | after | |
| --- | ---: | ---: | ---: |
| step 1: `bench-class` | 373,680,934 | 318,134,572 | -14.9% |
| step 2: `method-call` | 200,323,006 | 145,174,615 | -27.5% |
| step 2: `Dog.new(name => "Rex", legs => $i, breed => "Lab")` x 40,000 | 597,380,404 | 359,032,635 | -39.9% |

`bench-ctor` reaches a user `new(*%_)`, whose slurpy needs the Pairs, and is
unchanged.
