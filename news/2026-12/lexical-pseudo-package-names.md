# `LEXICAL::`, `DYNAMIC::` and `OUR::` name the variable itself

- `::<$x> =:= $x`, `LEXICAL::<$x> =:= $x` and `$LEXICAL::x =:= $x` are `True`.
- `$LEXICAL::x` and `$DYNAMIC::x` find a variable declared after the closure
  that reads it, and the caller's variables in an `EVAL`. A name no scope
  declares gives `Nil`.
- `OUR::{'@a'} = [1, 2]` keeps the Array as one item, and an entry that an
  `our @a` made refuses the assignment.
- `EVAL 'R[Str]'` parameterizes a role that the calling code imported
  (#24603).
