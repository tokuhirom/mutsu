# `multi` candidates are ordered as rakudo orders them

The order in which `callsame`, `nextsame` and `nextcallee` visit the candidates
of a multi now comes from rakudo's topological sort of their declared
signatures. mutsu added up how deep the types are, which put unrelated
candidates in the wrong order. The choice of the first candidate changed in the
same way (#24908):

- A candidate without an optional positional takes the call from one with it,
  and two candidates with optional positionals are ambiguous.
- `is default` stands alone among the candidates it ties with.
- Of two equal candidates in one role, the first is composed.

Calls that name several classes changed as well:

- `$b.A::m` no longer runs a method of the class of `$b` when `A` has none; it
  dies with `X::Method::InvalidQualifier`, and `$b.?A::m` answers `Nil`.
- `$obj.*m` and `$obj.+m` report an ambiguous call, stop at the first class
  that cannot dispatch it, and reach the built-in methods of the parents:
  `A.new.*gist` holds the answers of `A` and of `Mu`.
- A `.wrap` around the dispatcher runs for `.*m`, `.+m`, `.A::m` and for a call
  no candidate takes.
- `method m("a")` refuses another value also when it is the only method.
- `samewith` in a multi method starts the dispatcher of the class that declares
  the candidate, not a method a subclass put before it.
