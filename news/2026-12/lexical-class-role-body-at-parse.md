# A lexical class doing a role with a body composes at parse time

A lexical class (`my class D does R { }`) that does a role whose body runs
statements now composes at parse time, as an `our` class already did
(#20911). The class's compose runs through the parse-time `BEGIN` path and
registers the class under its declaration-site key, which the unit's
declaration adopts; the scope's name stays unbound until the run binds it.
So the role body runs once, at the class's closing `}`, and a later `BEGIN`
is no longer held in the prologue.

A role body statement that binds (`my $w := $z`) now counts as one that runs
when a class composes the role, as an assignment does, so such a role and the
classes doing it compose at parse time too.
