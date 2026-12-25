use Test;

# A routine's own `my $*x` is a binding of the call: callees find it by name,
# a store through either side reaches the other, and it ends with the call.

plan 25;

sub read-q { $*Q }
sub bump-q { $*Q = $*Q + 1; $*Q++; Nil }

sub decl($x) { my $*Q = $x; read-q() }
is (decl($_) for 1..5).join(','), '1,2,3,4,5', 'a callee reads each call\'s own binding';

sub written($x) { my $*Q = $x; bump-q(); $*Q }
is (written($_ * 10) for 1..3).join(','), '12,22,32', 'a callee\'s store reaches the declaring call';

sub nested($n) {
    my $*Q = $n;
    my $inner = $n > 0 ?? nested($n - 1) !! '';
    "$*Q$inner" ~ read-q()
}
is nested(3), '32100123', 'recursive calls keep separate bindings';

sub outer-after($x) { my $*Q = $x; { my $*Q = 'in'; read-q() eq 'in' or die }; read-q() }
is (outer-after($_) for 1..2).join(','), '1,2', 'an inner block\'s binding ends with the block';

sub shadow-param($x) { my $*Q = "o$x"; sub deep { my $*Q = "d$x"; read-q() }; deep() ~ read-q() }
is shadow-param(7), 'd7o7', 'a callee\'s own binding hides the caller\'s';

throws-like { decl(1); $*Q.Str; die 'found' unless $*Q ~~ Failure; $*Q.sink; $*Q.throw }, X::Dynamic::NotFound,
    'the binding is gone after the call';

# Arrays, hashes and lists in a scalar.
sub items-of($x) { my $*Q = $x; my $n = 0; $n++ for $*Q; $n ~ '/' ~ read-q().elems }
is items-of((1, 2, 3)), '1/3', 'a List is itemized';
is items-of([1, 2]), '1/2', 'an Array is itemized';
my @src = 1, 2;
sub keep-array { my $*Q = @src; $*Q.push(3); @src.elems }
is keep-array(), 3, 'an Array is stored by reference';

# Nil and no initializer.
sub nil-decl { my $*Q = Nil; $*Q.raku }
is nil-decl(), 'Any', 'Nil resets to Any';
sub no-init { my $*Q; my $was = $*Q.raku; $*Q = 4; $was ~ read-q() }
is no-init(), 'Any4', 'no initializer';

# Typed dynamics keep their check.
sub typed($x) { my Int $*Q = $x; $*Q }
is typed(3), 3, 'a typed dynamic takes its type';
throws-like { typed('a') }, X::TypeCheck::Assignment, 'a typed dynamic refuses another';
sub typed-late($v) { my Int $*Q = 1; sub st { $*Q = $v }; st(); $*Q }
throws-like { typed-late('a') }, X::TypeCheck::Assignment, 'a callee\'s store is checked too';

# Names and binding.
sub var-name { my $*Q = 1; $*Q.VAR.name }
is var-name(), '$*Q', 'the container is named';
sub bound { my $h = 1; my $*Q := $h; bump-q(); $h }
is bound(), 3, 'a bound dynamic shares its source';
sub rebound { my $*Q = 1; my $h = 5; $*Q := $h; $h = 6; read-q() }
is rebound(), 6, 'a rebound dynamic follows its new source';
sub rw($x is rw) { $x = 9 }
sub to-rw { my $*Q = 1; rw($*Q); read-q() }
is to-rw(), 9, 'an `is rw` parameter writes the dynamic';

# The output handles are read by name under both spellings.
class Sink { has $.text = ''; method print(*@a) { $!text ~= @a.join; True }; method flush { } }
sub captured($what) { my $s = Sink.new; { my $*OUT = $s; print $what; say 'x' }; $s.text }
is captured('a'), "ax\n", 'print and say follow a block\'s $*OUT';
sub captured-routine($what) { my $s = Sink.new; my $*OUT = $s; print $what; say 'y'; my $t = $s.text; $t }
is (captured-routine($_) for <a b>).join, "ay\nby\n", 'and a routine\'s';

# CALLER, DYNAMIC, loops and threads.
sub via-dynamic { DYNAMIC::<$*Q> }
sub through { my $*Q = 'dyn'; via-dynamic() }
is through(), 'dyn', 'DYNAMIC:: finds it';
sub looped { my @r; for 1..3 { my $*Q = $_; bump-q(); @r.push(read-q()) }; @r.join(',') }
is looped(), '3,4,5', 'a declaration in a loop body is fresh each time';
sub in-thread($x) { my $*Q = $x; await start { read-q() } }
is (in-thread($_) for 1..3).join(','), '1,2,3', 'a started block sees the declaring call\'s binding';
is (await (^8).map(-> $i { start { decl($i) } })).join(','), '0,1,2,3,4,5,6,7', 'calls on several threads';
sub two($a, $b) { my $*P = $a; my $*Q = $b; sub both { "$*P$*Q" }; both() }
is two(1, 2) ~ two(3, 4), '1234', 'two dynamics in one routine';
