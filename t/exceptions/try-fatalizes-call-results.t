use Test;

# A `try` block and a `use fatal` scope pass every call result through
# rakudo's FATALIZE: a Failure returned by a sub or method call is thrown,
# even one already marked handled. A bare variable read is not a call and
# keeps its Failure, the statement form `try EXPR` does not fatalize, and the
# direct operand of a truth or definedness test is exempt (#18624). Every
# expected value was checked against rakudo.

plan 34;

my $h = Failure.new("h");
$h.so;    # handled
sub r() { $h }
class K { method m { $h } }

# `$!` belongs to the routine, so each case reads it at the unit level.
my $v;

$v = try { r() }; is "{$v.^name} {$!.^name}", 'Any X::AdHoc', 'a sub call result';
$v = try { $h.self }; is "{$v.^name} {$!.^name}", 'Any X::AdHoc', 'a method call result';
$v = try { K.new.m }; is "{$v.^name} {$!.^name}", 'Any X::AdHoc', 'a user method call result';
$v = try { $h }; is "{$v.^name} {$!.^name}", 'Failure Nil', 'a bare variable read keeps the Failure';
$v = try r(); is "{$v.^name} {$!.^name}", 'Failure Nil', 'the statement form try EXPR does not fatalize';
$v = try { r(); 1 }; is "{$v.^name} {$!.^name}", 'Any X::AdHoc', 'a sunk call result';
$v = try { my $x = r(); 7 }; is "{$v.^name} {$!.^name}", 'Any X::AdHoc', 'an assigned call result';
$v = try { "zz".Int }; is "{$v.^name} {$!.^name}", 'Any X::Str::Numeric', 'a built-in method Failure';
$v = try { r() + 1 }; is "{$v.^name} {$!.^name}", 'Any X::AdHoc', 'an operand of arithmetic';
$v = try { "{r()}" }; is "{$v.^name} {$!.^name}", 'Any X::AdHoc', 'an interpolated call';
$v = try { True ?? r() !! 2 }; is "{$v.^name} {$!.^name}", 'Any X::AdHoc', 'a ternary branch';
$v = try { r() ~~ Failure }; is "{$v.^name} {$!.^name}", 'Any X::AdHoc', 'the left side of ~~';
$v = try { with r() { 1 } }; is "{$v.^name} {$!.^name}", 'Any X::AdHoc', 'the topic of with';
$v = try { r() andthen 5 }; is "{$v.^name} {$!.^name}", 'Any X::AdHoc', 'the left side of andthen';
$v = try { (r()) || 5 }; is "{$v.^name} {$!.^name}", 'Any X::AdHoc', 'a parenthesized operand is fatalized';
$v = try { (1,).map({ r() }).eager; 1 }; is "{$v.^name} {$!.^name}", 'Any X::AdHoc', 'a call in a map block';
$v = try { (1, 2).grep({ r() }); 1 }; is "{$v.^name} {$!.^name}", 'Any X::AdHoc', 'a call in a grep block';
$v = try { { r() }(); 1 }; is "{$v.^name} {$!.^name}", 'Any X::AdHoc', 'a call in a called nested block';
$v = try { my $c = { r() }; 3 }; is "{$v.^name} {$!.^name}", 'Int Nil', 'an uncalled block does nothing';
$v = try { my $i = try { r() }; ($i // 'inner') ~ '!' }; is "{$v.^name} {$!.^name}", 'Str Nil',
    'an inner try traps its own fatalized call';

# The operand of a truth or definedness test is exempt.
$v = try { r() || 5 }; is "{$v.^name} {$!.^name}", 'Int Nil', 'the left side of ||';
$v = try { r() // 5 }; is "{$v.^name} {$!.^name}", 'Int Nil', 'the left side of //';
$v = try { r() && 5 }; is "{$v.^name} {$!.^name}", 'Failure Nil', 'the left side of &&';
$v = try { r() or 1 }; is "{$v.^name} {$!.^name}", 'Int Nil', 'the left side of or';
$v = try { if r() { 1 } else { 2 } }; is "{$v.^name} {$!.^name}", 'Int Nil', 'an if condition';
$v = try { unless r() { 1 } }; is "{$v.^name} {$!.^name}", 'Int Nil', 'an unless condition';
$v = try { while r() { last }; 1 }; is "{$v.^name} {$!.^name}", 'Int Nil', 'a while condition';
$v = try { r() ?? 1 !! 2 }; is "{$v.^name} {$!.^name}", 'Int Nil', 'a ternary condition';
$v = try { !r() }; is "{$v.^name} {$!.^name}", 'Bool Nil', 'prefix !';
$v = try { so r() }; is "{$v.^name} {$!.^name}", 'Bool Nil', 'prefix so';
$v = try { defined r() }; is "{$v.^name} {$!.^name}", 'Bool Nil', 'defined';

# use fatal is lexical: a routine or closure declared under it fatalizes.
sub f1() { use fatal; my $x = r(); 'no throw' }
throws-like { f1() }, X::AdHoc, 'use fatal in a sub';
sub f2() { use fatal; my $x = $h; 'no throw' }
is f2(), 'no throw', 'use fatal leaves a handled Failure read from a variable';
my &c = { use fatal; r(); 'no throw' };
throws-like { c() }, X::AdHoc, 'use fatal in a closure';
