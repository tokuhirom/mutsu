use Test;

# `f(x => $v)` / `f(:$v)`: a sub call site passes the variable's value
# out-of-band and tags it with the variable only where a Pair is built.
# Every callee that needs the container must still get it.

plan 16;

sub plain(:$x) { $x }
sub vee(:$v) { $v }
sub rw(:$x! is rw) { $x = 10 }
sub raw(:$x is raw) { $x = 20 }
sub slurp(*%h) { %h<x> = 30 }
sub cap(|c) { c<x> = 40 }
sub typed(Int :$x) { $x.^name }
multi m(Int :$x!) { "Int" }
multi m(Str :$x!) { "Str" }

my $v = 1;
is plain(x => $v), 1, 'a plain named parameter takes the value';
is vee(:$v), 1, ':$v names the key v';
rw(x => $v);
is $v, 10, 'an rw named parameter writes through';
raw(x => $v);
is $v, 20, 'a raw named parameter writes through';
cap(x => $v);
is $v, 40, 'a capture writes through after an is raw named binding';
slurp(x => $v);
is $v, 30, 'a named slurpy writes through';
cap(x => $v);
is $v, 40, 'a capture still writes through after a later named slurpy binding';

my $x = 5;
rw(:$x);
is $x, 10, ':$x into an rw named parameter';
cap(x => $x);
is $x, 40, 'a capture writes through after an is rw named binding';

my int $n = 3;
is typed(x => $n), "Int", 'a native int variable binds a typed named parameter';
is m(x => $n), "Int", 'multi dispatch on a named variable value';
my $s = "a";
is m(x => $s), "Str", 'multi dispatch on a Str variable';

my $p = (a => 1);
is plain(x => $p).^name, "Pair", 'a Pair held in a variable is the value';

my $outer = 1;
my &closure = { rw(x => $outer) };
closure();
is $outer, 10, 'a captured outer variable is written through from a closure';

my $sum = 0;
for ^50 -> $i { $sum += plain(x => $i) }
is $sum, 1225, 'a loop parameter as a named value';

my \t = 7;
is plain(x => t), 7, 'a sigilless term as a named value';
