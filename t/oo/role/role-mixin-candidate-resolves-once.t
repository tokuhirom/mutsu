use Test;

# Mixing a parametric role into a value selects its candidate once: the
# candidate's `where` clauses run as often as rakudo runs them (twice for one
# `$x does R[...]`: the parameterisation and its composition), not once more
# for the pun class and its parent composition (#18003).

plan 12;

my $n = 0;
sub check($) { $n++; True }

role R[Routine $r, $lib where { check($_) }] {
    method lib { $lib }
    method r { $r }
}

sub f() { }
sub g() { }

&f does R[&f, 'libc'];
is $n, 2, 'one parameterised mixin runs the where clause twice';
is &f.lib, 'libc', 'the mixin carries its argument';
ok &f.r === &f, 'and the routine argument by identity';
ok &f ~~ R, 'the routine does the role';

$n = 0;
&g does R[&g, 'libm'];
is $n, 2, 'a second mixin of the same role selects again';
is &g.lib, 'libm', 'with its own argument';
is &f.lib, 'libc', 'and leaves the first one alone';

role N[:$v where { check($_) }] { method v { $v } }
$n = 0;
my $p = 1 but N[:v<hi>];
is $p.v, 'hi', 'a named type parameter binds by name';
is $n, 2, 'and its where clause runs twice too';

role M[Int $x] { method which { 'int' } }
role M[Str $x] { method which { 'str' } }
is (1 but M[5]).which, 'int', 'a role group picks the Int candidate';
is (1 but M['s']).which, 'str', 'and the Str candidate';

class C does R[&f, 'libz'] { }
is C.new.lib, 'libz', 'a class composing the role still binds its argument';
