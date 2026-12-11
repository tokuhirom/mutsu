use Test;

# A `BEGIN` written in a role body runs once, while the role is declared,
# whatever the parse made of it: also when it stays out of the parse-time run
# (it reads `$?ROLE`, or an earlier role keeps it in the prologue). It does
# not run again per composition, nor per run of the routine that declares the
# role, and it runs for a role nobody composes (#21001). Checked against
# rakudo.

plan 7;

my @log;
role S[$a] { BEGIN 1 }
role R { BEGIN @log.push: 'r ' ~ $?PACKAGE.^name }
role Q { BEGIN @log.push: 'q ' ~ $?ROLE.^name ~ ' ' ~ ::?ROLE.^name; method m { 'm' } }
role N { BEGIN @log.push: 'n ' ~ $?ROLE.^name }
my @at-start = @log;
is-deeply @at-start, ['r R', 'q Q Q', 'n N'], 'each BEGIN ran before the mainline, in its role';

class C does R does Q { }
class D does R does Q { }
is-deeply @log, ['r R', 'q Q Q', 'n N'], 'no composition runs them again';
is C.m, 'm', 'the role composes';

my @p;
role P[$a] {
    BEGIN @p.push: $a.raku;
    my $x = 5;
    BEGIN @p.push: $x.raku;
    BEGIN @p.push: $?ROLE.^name ~ ' ' ~ $?PACKAGE.^name;
}
class E does P[1] { }
class F does P[2] { }
is-deeply @p, ['Any', 'Any', 'P P'], 'a parametric role body: once, before any argument';

my @nested;
class A { role M { BEGIN @nested.push: $?ROLE.^name ~ ' ' ~ $?PACKAGE.^name } }
is-deeply @nested, ['A::M A::M'], 'a role nested in a class';

my @once;
sub declares { my role L { BEGIN @once.push: $?ROLE.^name }; 1 }
declares() for ^3;
is-deeply @once, ['L'], 'a role declared in a routine runs its BEGIN once';

my $evaled = EVAL q[my $n; role V { BEGIN $n = $?ROLE.^name }; $n];
is $evaled, 'V', 'in an EVAL unit too';
