use Test;

# An element assignment whose target is an expression (`A.new[4] = 1`)
# dispatches to a user three-argument `postcircumfix:<[ ]>` /
# `postcircumfix:<{ }>` candidate before ASSIGN-POS / ASSIGN-KEY, as the
# same assignment through a variable does (#21814). Checked against
# rakudo 2026.11.
plan 6;

my @log;
class A {
    method ASSIGN-POS($i, \v) { @log.push: "ASSIGN-POS $i" }
    method ASSIGN-KEY($k, \v) { @log.push: "ASSIGN-KEY $k" }
}
multi sub postcircumfix:<[ ]>(A:D \a, $pos, $v) { @log.push: "assign $pos" }
multi sub postcircumfix:<{ }>(A:D \a, $key, $v) { @log.push: "key assign $key" }

A.new[4] = 1;
is @log.pop, 'assign 4', 'an expression target reaches the positional assignment form';
my $a = A.new;
$a[5] = 1;
is @log.pop, 'assign 5', 'a variable target too';
A.new<x> = 1;
is @log.pop, 'key assign x', 'an expression target reaches the associative assignment form';
sub make() { A.new }
make()[6] = 2;
is @log.pop, 'assign 6', 'a call result as the target';

class B { method ASSIGN-POS($i, \v) { @log.push: "B ASSIGN-POS $i" } }
B.new[7] = 1;
is @log.pop, 'B ASSIGN-POS 7', 'a class with no candidate still takes ASSIGN-POS';

class H { has @.a }
my $h = H.new; $h.a[1] = 5;
is-deeply $h.a, [Any, 5], 'an accessor-returned array still stores its element';
