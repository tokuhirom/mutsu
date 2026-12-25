# Named `:@*A` parameters, regexes in methods, and hyper sequences read once

- A named parameter that is a dynamic array, hash or code variable (`:@*A`,
  `:%*H`, `:&*C`) is bound. The call used to die with "Unexpected named
  argument".
- A regex literal in a method finds the rules of a grammar that the class or
  role body declares: `<In::as>` with `my grammar In` in the class.
- The elements of a `HyperSeq` or a `RaceSeq` can be read once. A second
  `.elems`, `.sum` or `.list` throws `X::Seq::Consumed`, as in Rakudo;
  `.cache` keeps the elements.
