use v6;
use Test;

# A BEGIN reaches the unit's `our %h` at parse time, as it reaches an `our $x`
# or `our @a` (ADR-20414 B1): the unit pad holds the hash, which the unit's
# declaration adopts and publishes in GLOBAL.

plan 6;

our %h;
BEGIN { %h<a> = 1 }
is-deeply %h, %(a => 1), 'a BEGIN stores into an our hash';
is-deeply %GLOBAL::h, %(a => 1), '... which GLOBAL holds';

our %g;
sub f { %g<z> = 9 }
BEGIN f();
is %g<z>, 9, 'a unit routine a BEGIN calls stores into it';

our %i = x => 1;
my $seen;
BEGIN { $seen = %i.elems; %i<b> = 2 }
is $seen, 0, 'it is empty at BEGIN time';
is-deeply %i, %(x => 1), 'its initializer runs after';

our %m;
BEGIN { %m<q> = 5 }
sub r { %m<q> }
is r(), 5, 'a routine reads what the BEGIN stored';
