use Test;

# A plain named rename (`:color(:$colour)`, `:color($c)`, a rename chain)
# takes the light named call path (#7573). Each shape is called twice, so the
# repeat call -- the one a call site's cache routes to the light path -- is
# checked against the first.

plan 15;

sub foo(:color(:$colour)) { $colour + 1 }
is (foo(:color(1)) xx 2).join(','), '2,2', 'the outer key binds the leaf';
is (foo(:colour(2)) xx 2).join(','), '3,3', 'the inner key binds the leaf';
my $s = 0;
$s += foo(:color($_)) for ^1000;
is $s, [+](1..1000), 'a hot loop binds every call';

sub color() { 'outer-color' }
sub wrapper-name(:color(:$colour)) { (color(), $colour // 'undef').join('/') }
is (wrapper-name(:color<red>) xx 2).join(','), 'outer-color/red,outer-color/red',
    'the wrapper name is no variable of the body';
is (wrapper-name() xx 2).join(','), 'outer-color/undef,outer-color/undef',
    'an unsupplied rename leaves its leaf undefined';

sub ro(:color(:$colour)) { $colour = 5; $colour }
for ^2 {
    throws-like { ro(:color(1)) }, Exception, message => /readonly/,
        'the leaf is readonly';
}

sub positional-leaf(:color($c)) { $c * 2 }
is (positional-leaf(:color(21)) xx 2).join(','), '42,42', 'a positional leaf binds';
throws-like { positional-leaf(:c(1)) }, Exception, message => /'Unexpected named argument'/,
    'a positional leaf name is no caller key';

sub chain(:m(:matrix(:$c))) { $c }
is (chain(:m(1)), chain(:matrix(2)), chain(:c(3))).join, '123', 'a rename chain binds at every level';
is (chain(:m(1)), chain(:matrix(2)), chain(:c(3))).join, '123', '...on a repeat call too';

sub required(:color(:$colour)!) { $colour }
throws-like { required(|%()) }, Exception, message => /'Required named parameter'/,
    'a required rename is still required';

sub mixed(:a(:$x), Int :$n = 3) { "$x $n" }
is (mixed(:a<z>) xx 2).join(','), 'z 3,z 3', 'a rename next to a typed default';

throws-like { foo(:shade(1)) }, Exception, message => /'Unexpected named argument'/,
    'an unknown named argument is still rejected';

sub outer-destructure(:x($r) ($a, $b)) { "$a-$b" }
is (outer-destructure(x => (1, 2)) xx 2).join(','), '1-2,1-2',
    'a rename with a trailing sub-signature still destructures';
