# `fail` in a CATCH leaves the routine that installed it

A CATCH handler runs at the throw site, several frames below the routine
that declared it. A `return` it raises was already stamped with that
routine's id, so the frames in between let it pass. A `fail` was not: the
first routine frame on the way out took it as its own `fail` and returned a
Failure from there. When that frame was a method declared `--> Nil` ending
in a method call, it discarded the Failure, and the routine with the CATCH
ran on past the throw as if nothing had happened (#21881).

The handler now stamps a `fail` it raises with the installing routine's id,
the same way it stamps a `return`. JSON::Schema's `dependencies` and
`if`/`then`/`else` checks, which `fail` from a CATCH around a `--> Nil`
validator, now reject invalid documents.
