# Methods that use `do { ... }` or call imported subs run compiled

The specializing tier (ADR-22989) now runs two more shapes to their end instead
of handing the method back to the interpreter part-way:

- `do { ... }` in value position, such as `my $x = do { my $y = ...; $y * 2 }`;
- calls of subs and multis that came in through `use`, and of built-ins called
  in a file that has a `use`.

Two packages that call the same imported multi in turn no longer evict each
other's remembered dispatch.
