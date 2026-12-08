# Parameter post-constraints, `::?CLASS::D:` and labeled `for` parse like rakudo

The first REA-only ecosystem sweep (ADR-20342) found five distributions that
could not even load because of three parser gaps:

- A parameter is `param_var trait* post_constraint*`, so `is` traits and a
  `where` clause may come before a `(...)` / `[...]` sub-signature:
  `@command is copy [$cmd, *@args]` (Proc::Feed, App::ecogen) and
  `:$fuzzed! where Map|List (:$returns, :&test)` (Test::Fuzz). A trait argument
  now has to follow the trait name directly, as in rakudo, so
  `$x is copy (:$a)` unpacks its argument instead of silently swallowing the
  sub-signature as a trait argument.
- `method m(::?CLASS::D: $x)` is the pseudo-type followed by a type capture
  `::D`; it was read as an invocant marker (Getopt::Advance, Getopt::Kinoko,
  App::snippet).
- `LABEL: for ...` now reuses the ordinary `for` parser, so a labeled loop
  accepts a `<->` rw pointy block (Markit) like an unlabeled one, and
  `LABEL: do given ... { }` labels a non-block `do` statement (LibGit2).
