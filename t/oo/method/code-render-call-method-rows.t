use Test;

# `gist`/`raku` of a code object are `Routine`'s and `Block`'s rows, a
# Block's `gist` is `Mu.gist`'s `raku`, and `callwith`/`nextwith` are `Code`'s
# rows (ADR-11276 §9.234).

plan 14;

sub foo($a, $b) { $a + $b }
is &foo.gist, '&foo', 'a named sub gists as &name';
ok &foo.raku.starts-with('sub foo ($a, $b)'), 'a named sub renders its signature';

my $blk = -> $x { $x };
ok $blk.gist.starts-with('-> $x {'), "a block's gist is its raku";
ok $blk.raku.starts-with('-> $x {'), 'a block renders its signature bare';
is sub ($x) { }.gist, 'sub { }', 'an anonymous sub gists without its signature';

my $m = 'gist';
is &foo."$m"(), '&foo', 'a dynamic name reaches the same row';
ok &foo.can('gist').elems > 0, '.can sees gist on a sub';
ok &foo.can('raku').elems > 0, '.can sees raku on a sub';

is &foo.callwith(2, 3), 5, '&f.callwith calls the routine with the arguments';
sub named(:$x) { $x * 2 }
is &named.callwith(:x(4)), 8, 'callwith passes named arguments';
$m = 'callwith';
is &foo."$m"(1, 1), 2, 'a dynamic callwith reaches the same row';

sub target-sub($v) { "got $v" }
sub forwarder { &target-sub.nextwith(7); 'not reached' }
is forwarder(), 'got 7', "nextwith returns the callee's value from the caller";
sub forward-named(:$x) { "named $x" }
sub forwarder2 { &forward-named.nextwith(:x(3)); 'not reached' }
is forwarder2(), 'named 3', 'nextwith passes named arguments';

is (-> $a, $b { $a * $b }).callwith(3, 4), 12, 'callwith on a block';
