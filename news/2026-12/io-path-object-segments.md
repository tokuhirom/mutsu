# `IO::Path.add`/`child`/`sibling` join an object by its `Str` on every route

`$path.add($obj)` joins `$obj.Str` onto the path, as in Rakudo. mutsu did this
in a by-name dispatcher arm that a call on a named receiver
(`my $p = '/tmp'.IO; $p.add($obj)`) never reached, so it joined the object's
default name (`/tmp/Seg<20>`) instead. The three methods are now interpreter
rows that resolve an object segment through its `Str` before the join, and
the arm is gone (ADR-11276 §9.247).
