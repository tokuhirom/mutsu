use Test;

# A class whose header `does` a user role the parse composed, and whose body
# only declares, composes at parse time too, as rakudo composes it at its
# closing `}`: a later BEGIN reaches the class, the methods the role gave it
# and its type relations (#20911, ADR-20414).

plan 12;

role R { method m { 'rm' }; method n { 'rn' } }
class A does R { method own { 'own' } }

my ($m, $own, $does);
BEGIN $m = A.new.m;
BEGIN $own = A.own;
BEGIN $does = A ~~ R;
is $m, 'rm', 'a BEGIN calls a method the role composed into the class';
is $own, 'own', "... and the class's own method";
ok $does, '... and sees that the class does the role';

is A.new.n, 'rn', 'the composed method works at run time';
ok A.new ~~ R, 'the instance does the role at run time';
is A.^roles.map(*.^name).join(','), 'R', 'the class lists the role once';

# A role with an attribute and a default, and a class that adds its own.
role HasX { has $.x = 3; method twice { $!x * 2 } }
class B does HasX { has $.y = 4 }
my $twice;
BEGIN $twice = B.new(x => 5).twice;
is $twice, 10, 'a BEGIN reaches the role attribute through the composed class';
is B.new.x + B.new.y, 7, 'both defaults hold at run time';

# Two roles, and a role that does another.
role Base { method b { 'b' } }
role Mid does Base { method mid { 'mid' } }
class C does Mid does R { }
my $both;
BEGIN $both = C.b ~ C.mid ~ C.m;
is $both, 'bmidrm', 'a class doing a role that does another composes at parse time';

# A core role keeps the run-time registration: its default methods come
# from a prelude the unit declares after the parse.
class It does Iterator { has $.n = 0; method pull-one { $!n++ < 2 ?? $!n !! IterationEnd } }
is Seq.new(It.new).list.join(','), '1,2', 'a class doing a core role still works';

# A lexical role of a scope around the class hides the unit's role.
sub inner {
    my role R { method m { 'inner' } }
    my class D does R { }
    D.m
}
is inner(), 'inner', 'a lexical role of the scope is the one the class does';

# The role keeps its own identity: a later punning still works.
is R.new.m, 'rm', 'the role still puns';
