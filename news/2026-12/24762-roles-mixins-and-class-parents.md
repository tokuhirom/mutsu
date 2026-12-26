# Roles, mixins and class parents that come from roles

Comparing 6,000 random programs of roles and classes with Rakudo turned up a
group of differences, now fixed (#24762):

- The body of a role's `proto method` runs, in a class, in a mixin, in a
  qualified call and when a method defers to it.
- A class that a role inherits from (`role R is P`) is a parent of the mixin
  `5 but R` too: its methods answer, `~~ P`, `.isa`, `.can` and `.^mro` know it.
- `FALLBACK` of a role is asked by a mixin of a built-in value and by the role's
  type object.
- An attribute of a role mixed in with `does` starts as its declared type, and
  each object gets an array or hash of its own.
- `$?CLASS` in a role's method is the mixin type (`Int+{R}`) or, in a call such
  as `self.R::m`, the class that does the role.
- The class parents of the roles a class does stand behind the class's own
  parents, those of the last role first. A class that arrives twice is refused:
  `Package 'C' already has parent 'P'`.
- A method that a class gets through two roles runs once in a `callsame` chain,
  and one that the class replaces is not reached any more.
- `multi method m(Int $x)` of a class no longer drops the role's
  `multi method m(Int $x = 1)`.
- `.^roles` of a mixin lists the roles its roles do, and `.^concretization`
  finds them.
- `5 but R[3]` keeps the body lexicals of `R[3]` apart from those of `R`.
- `callsame` from the `gist` or `raku` of a class whose name is declared twice
  shows the name as written.
