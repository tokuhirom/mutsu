# Twenty modules that had stopped passing work again

The December 23 ecosystem sweep found twenty distributions that had stopped
passing (#23362 to #23381). The causes, all fixed:

- A type's own `proto method` again hides the `only` method of that name in a
  role it composes (App::Ecosystems, CLI::Ecosystem, Ecosystem,
  Ecosystem::Cache, Map::Match, ParaSeq, Prompt::Expand, REPL).
- `Pointer[uint8]` in a method body names the parameterized type
  (Arrow::IPC, MQ::Posix).
- A topicless `else` of `with %h{$k}` no longer affects the next `with`
  (CSS::Properties).
- `my \a = my \b = 5` works (English).
- `method m(:p(:$x) is copy)` makes `$x` writable (Math::Nearest).
- `samewith` in a block that runs after its routine returned calls that
  routine again (Pod::Contents).
- A class whose last name part is that of a CStruct is no CStruct (Pop).
- `with %h<k> { %h<k> := ... }` keeps the new binding (PURL).
- `to-json` and `.values` read a `.map` or `.grep` that has not run yet
  (Rakuish, Red).
- A class that does `P["a"]` is narrower than `P` in a multi dispatch, and an
  element of a hash or array coerces into an enum (SQL::Abstract).
- `my @a is List = Seq.new($iterator)` reads the iterator (String::Utils).
