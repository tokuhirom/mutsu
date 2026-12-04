# A parse-time BEGIN reaches typed and grouped unit variables

A top-level `BEGIN` of the program that wrote a typed scalar of the unit
(`my Channel $C; BEGIN $C .= new`) or an element of a grouped declaration
(`my (@g1, @g2); BEGIN @g1 = ...`) waited for the BEGIN-time prologue: only
plain, untyped variables had a parse-time container (#20166).

Now:

- A scalar whose type is a core type gets a unit-pad container holding the
  type object, as rakudo's `BEGIN` sees it, with the type's check on
  assignment. A `.=` builds the value there, and a wrong assignment fails at
  BEGIN time with the usual `X::TypeCheck::Assignment`.
- Each plain element of a grouped declaration gets its own container.

Both run at parse time, and the unit adopts the containers (ADR-20166 §2.1).
