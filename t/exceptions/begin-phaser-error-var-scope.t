use Test;

plan 9;

my $earlier;
BEGIN { try EVAL q[die "x"] }
is $!.^name, 'Nil', 'an EVAL exception caught by a prologue BEGIN stays in the phaser';

my $seen;
BEGIN { try EVAL q[die "x"]; $seen = $!.^name }
is $seen, 'X::AdHoc', 'the BEGIN body can still read its caught exception';
is $!.^name, 'Nil', 'reading the phaser exception does not publish it to the unit';

my $later;
BEGIN { try die "x" }
is $!.^name, 'Nil', 'a directly caught exception stays in the phaser too';

my $check_seen;
CHECK { try EVAL q[die "x"]; $check_seen = $!.^name }
is $check_seen, 'X::AdHoc', 'a CHECK phaser can read its caught exception';
is $!.^name, 'Nil', 'the CHECK exception does not leak into the unit';

try EVAL q[my $v; BEGIN { die "inner" }];
is $!.^name, 'X::Comp::BeginTime', 'an escaping BEGIN error is still wrapped';

try EVAL q[my $v; BEGIN { try die "inner" }; die "outer"];
is $!.message, 'outer', 'an EVAL error after a caught BEGIN reaches its caller';

my $read_outer;
BEGIN $read_outer = { $!.^name }
my $observed_outer;
my $closure_barrier;
BEGIN { try die "x"; $observed_outer = $read_outer() }
is $observed_outer, 'Nil', 'a closure from outside the phaser keeps the outer error variable';
