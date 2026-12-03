use Test;

# A tier holding a `where`-refined candidate is trial-bound in order, and the
# first candidate that binds wins: the `where` of a tied candidate after it
# never runs. A candidate `nextsame`/`callsame`/`nextwith` defers to runs its
# `where` once, when the chain reaches it (#20064).

plan 9;

my @log;

multi sub a(Int $x where { @log.push('a1'); True }) { 'a1' }
multi sub a(Int $x where { @log.push('a2'); True }) { 'a2' }
@log = ();
is a(1), 'a1', 'the first tied candidate that binds wins';
is @log.join(','), 'a1', 'the tied candidate after it is never tried';

multi sub d(Int $x where { @log.push('d1'); False }) { 'd1' }
multi sub d(Int $x where { @log.push('d2'); True })  { 'd2' }
multi sub d(Int $x where { @log.push('d3'); True })  { 'd3' }
@log = ();
d(1);
is @log.join(','), 'd1,d2', 'trial binding stops at the first match';

subset Pos of Int where { @log.push('pos'); $_ > 0 };
multi sub e(Pos $x) { 'e1' }
multi sub e(Int $x where { @log.push('e2'); True }) { 'e2' }
@log = ();
e(1);
is @log.join(','), 'pos', 'a subset candidate that binds stops the scan too';

multi sub k(Int $x where { @log.push('k1'); True }) { @log.push('kb1'); nextsame }
multi sub k(Int $x where { @log.push('k2'); True }) { @log.push('kb2'); 'k2' }
@log = ();
is k(1), 'k2', 'nextsame reaches the next candidate';
is @log.join(','), 'k1,kb1,k2,kb2', 'its where runs once, when the chain reaches it';

proto sub p(|) {*}
multi sub p(Int $x where { @log.push('p1'); True }) { @log.push('pb1'); nextsame }
multi sub p(Int $x where { @log.push('p2'); True }) { @log.push('pb2'); 'p2' }
multi sub p(Int $x where { @log.push('p3'); True }) { @log.push('pb3'); 'p3' }
@log = ();
p(1);
is @log.join(','), 'p1,pb1,p2,pb2', 'through a proto too';

multi sub q(Int $x where { @log.push('q1'); True }) { @log.push('qb1'); callsame() ~ '!' }
multi sub q(Int $x where { @log.push('q2'); True }) { @log.push('qb2'); 'q2' }
@log = ();
q(1);
is @log.join(','), 'q1,qb1,q2,qb2', 'callsame runs the deferred where once';

multi sub r(Int $x where { @log.push("r1:$x"); True }) { @log.push('rb1'); nextwith(5) }
multi sub r(Int $x where { @log.push("r2:$x"); $x > 3 }) { @log.push('rb2'); "r2:$x" }
@log = ();
r(1);
is @log.join(','), 'r1:1,rb1,r2:5,rb2', 'nextwith checks the where against its own arguments once';
