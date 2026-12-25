# A multi's default runs once per call, and `STORE` gets the assigned value

- Choosing a multi candidate evaluates the default of an omitted parameter that
  has a `where` clause or a subset type. The call now binds that very value;
  it used to run the default and the clause a second time (#23892).
- A named parameter's default is checked against its subset type while choosing
  the candidate, as a positional one's is.
- In its own default a parameter is its type object:
  `sub f(Int $c = $c) { $c }; f()` answers `Int`.
- A failed qualified call of a multi (`M::f("a")`) lists the candidates.
- `@tied = @list.map(...)` hands the class's `STORE` the Seq itself; it used to
  hand over an empty list (#24013). An Array or a Hash arrives as that container.
- `my %b is MyBag = <a a b>`, with `class MyBag is BagHash`, works. A class
  `is Hash` refuses an odd list.
