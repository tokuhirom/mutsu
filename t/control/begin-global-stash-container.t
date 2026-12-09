use v6;
use Test;

# A BEGIN reaches the unit's `our @a` / `our %h` by its GLOBAL name at parse
# time (ADR-20414 B1, #20606): `@GLOBAL::a` / `%GLOBAL::h` is the same pad
# container as `@a` / `%h`, so a store through either name reaches the other.
# Computed at parse time, a later nested constant sees `@e` still empty.

plan 7;

our %k;
BEGIN { %GLOBAL::k<c> = 3 }
is-deeply %k, %(c => 3), 'a BEGIN stores into %GLOBAL::k';

our %m;
my $both;
BEGIN { %m<a> = 1; %GLOBAL::m<b> = 2; $both = %m.elems }
is $both, 2, '... the same hash as %m inside the BEGIN';
is-deeply %GLOBAL::m, %(a => 1, b => 2), '... and after it';

our @q;
BEGIN { @GLOBAL::q.push: 5; @GLOBAL::q[1] = 6 }
is-deeply @q, [5, 6], 'a BEGIN stores into @GLOBAL::q';

our %r;
my $seen;
BEGIN { %GLOBAL::r<x> = 1; $seen = %r<x> }
is $seen, 1, 'the unqualified name reads the store at BEGIN time';

my @e = 1, 2;
sub elems-at-parse { constant M = @e.elems; M }
is elems-at-parse(), 0, 'a later constant is still computed at parse time';

is-deeply %GLOBAL::k, %(c => 3), 'GLOBAL holds the hash';
