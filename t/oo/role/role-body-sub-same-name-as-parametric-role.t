use Test;

# A role's body sub keeps answering its own methods after a parametric role
# of the same compunit with a same-named body sub was composed (#19979). The
# parametric composition files its sub as private to the compunit, and that
# table used to answer every bare `q()` (and `&q`) in the compunit first.

plan 7;

role P[::T] { sub q() { 'P' }; method c { q() }; method pk { &q.package.^name } }
role R2 { sub q() { 'R2' }; method c { q() }; method pk { &q.package.^name } }

is P[Int].new.c, 'P', 'the parametric role calls its own sub';
is R2.new.c, 'R2', "another role's method calls its own same-named sub after it";
is P[Int].new.c, 'P', '... and the parametric role still calls its own';
is R2.new.pk, 'R2', "&q in the other role is that role's";

class C does R2 { }
is C.new.c, 'R2', 'a class composing the other role calls its sub too';

# A trait that wraps each body sub wraps only its own.
constant libname = 'x';
multi sub trait_mod:<is>(Routine $r, :$probe!) { $r.wrap(-> |c { "probe=" ~ $probe.raku }) }
role PW[::T] { sub w() is probe(libname) { }; method m { w() } }
role RW { sub w() is probe(2) { }; method m { w() } }
is PW[Int].new.m, 'probe="x"', "the parametric role's wrapped sub";
is RW.new.m, 'probe=2', "another role's same-named wrapped sub keeps its own wrap";
