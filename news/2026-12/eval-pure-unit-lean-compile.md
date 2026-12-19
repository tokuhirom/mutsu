# A pure-expression EVAL skips the declaration scans

An `EVAL` whose string is one pure expression (literals, operators, parentheses and calls) declares
nothing. Its compile still ran every pass that looks for declarations: `unit module` packaging,
routine and type shells, typed `my` constraints, type aliases, rebound scalars and the retry check.
Such a unit now compiles without them, and debug builds compile it both ways and check that the
emitted code is the same (ADR-22586 D6). This saves about 1-2% of a Brute-force-style `EVAL`
(#22586).
