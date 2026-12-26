use Test;

# A routine called often runs a specialized body. A type whose check looks at
# the value, not only at its kind, is still asked for each value.

plan 24;

subset Small of Int where * < 100;

my sub from(Int $k) { my UInt $x = $k; $x }
from(3) for ^600;
dies-ok { from(-7) }, 'my UInt $x = a negative Int';
is from(7), 7, 'and a good one after it';

my sub minus(Int $k) { my UInt $x = 500; $x = $x - $k; $x }
minus(3) for ^600;
dies-ok { minus(700) }, 'a later store into a UInt';
is minus(500), 0, 'down to 0 is fine';

my sub defined-uint(Int $k) { my UInt:D $x = $k; $x }
defined-uint(3) for ^600;
dies-ok { defined-uint(-1) }, 'my UInt:D $x';

my sub int8-decl(Int $k) { my int8 $x = $k; $x }
int8-decl(3) for ^600;
is int8-decl(300), 44, 'my int8 $x = 300 wraps';

my sub int8-store(Int $k) { my int8 $x = 0; $x = $x + $k; $x }
int8-store(3) for ^600;
is int8-store(300), 44, 'a later store into an int8 wraps';

my sub byte-store(Int $k) { my byte $x = 0; $x = $x + $k; $x }
byte-store(3) for ^600;
is byte-store(257), 1, 'a byte';

my sub uint16-store(Int $k) { my uint16 $x = 1; $x = $x * $k; $x }
uint16-store(3) for ^600;
is uint16-store(65537), 1, 'a uint16';

my sub int32-decl(Int $k) { my int32 $x = $k; $x }
int32-decl(3) for ^600;
is int32-decl(4294967299), 3, 'an int32';

my sub num32-store($k) { my num32 $x = 0e0; $x = $x + $k; $x }
num32-store(3e0) for ^600;
is num32-store(0.1e0), 0.10000000149011612e0, 'a num32 rounds';

my sub int-decl($k) { my int $x = $k; $x }
int-decl(3) for ^600;
dies-ok { int-decl(2**70) }, 'an int takes no big Int';

my sub subset-decl(Int $k) { my Small $x = $k; $x }
subset-decl(3) for ^600;
dies-ok { subset-decl(300) }, 'a subset';

my sub is-uint($k) { my $x = $k; $x ~~ UInt }
is-uint(3) for ^600;
is is-uint(-7), False, '~~ UInt';
is is-uint(7), True, '~~ UInt of a good one';

my sub is-small($k) { my $x = $k; $x ~~ Small }
is-small(3) for ^600;
is is-small(700), False, '~~ a subset';
is is-small(7), True, '~~ a subset of a good one';

my sub is-not-small($k) { my $x = $k; $x !~~ Small }
is-not-small(300) for ^600;
is is-not-small(7), False, '!~~ a subset';

my class C {
    method from(Int $k) { my UInt $x = $k; $x }
    method small(Int $k) { my $x = $k; $x ~~ Small }
    method ret(Int $k --> UInt) { my $x = $k; $x }
}
my $c = C.new;
for ^600 { $c.from(3); $c.small(3); $c.ret(3) }
dies-ok { $c.from(-1) }, 'my UInt $x in a method';
is $c.small(700), False, '~~ a subset in a method';
dies-ok { $c.ret(-1) }, 'a method that returns a UInt';

my &block = -> $v { my UInt $x = $v; $x };
block(3) for ^600;
dies-ok { block(-3) }, 'my UInt $x in a block';

# Types that the kind does decide.
my sub is-int($k) { my $x = $k; $x ~~ Int }
is-int(3) for ^600;
is is-int('a'), False, '~~ Int of a Str';
my sub is-c($k) { my $x = $k; $x ~~ C }
is-c(3) for ^600;
is is-c($c), True, '~~ a class';
