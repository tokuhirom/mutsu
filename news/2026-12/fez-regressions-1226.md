# Three distributions that stopped working since v2.0.0

- A `my regex` declared by a role's method and added with `.^add_method`
  becomes a rule of the class that does the role, so `Grammar::PrettyErrors`
  works again (#24415).
- `sub f(Cancellation :$c = Cancellation)` with an imported `Cancellation`
  no longer dies with "Default value '(Cancellation)' will never bind": the
  imported type hides the core type of that name (`LibTmux`, #24418).
- A term handed over by `sub EXPORT` can be called: `T(3.5)` coerces when it
  holds a type, and one that holds `Nil` can be called too
  (`Russian`, #24430).
