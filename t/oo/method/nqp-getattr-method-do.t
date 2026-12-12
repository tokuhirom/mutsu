use v6;
use Test;
use nqp;

# `nqp::getattr($method, Code, '$!do')` on a `Method` object answers the
# method's body as a code ref, as it does for a `Sub` (#21190): it names the
# method, runs with the invocant first, and its static outer
# (`nqp::p6staticouter`, ADR-21159) is the code the class was declared in.
# Answers checked against rakudo, except the static outer: rakudo names the
# class body block (`""`) first, mutsu compiles a class body into its
# enclosing code (docs/rakudo-divergences.md D7).

plan 7;

class C {
    method m($a) { $a * 2 }
    multi method k(Int $x) { "int $x" }
}

my $d := nqp::getattr(C.^find_method('m'), Code, '$!do');
ok nqp::iscoderef($d), 'a method\'s $!do is a code ref';
is nqp::getcodename($d), 'm', 'named as the method';
is $d(C, 21), 42, 'it runs with the invocant first';

my $k := nqp::getattr(C.^find_method('k').candidates[0], Code, '$!do');
is nqp::getcodename($k), 'k', 'a multi candidate\'s $!do is named as the method';
is $k(C, 3), 'int 3', 'and runs';

my $so := nqp::p6staticouter($d);
ok nqp::iscoderef($so), 'its static outer is a code ref';
is nqp::getcodename($so), '<unit>', 'the code the class was declared in';
