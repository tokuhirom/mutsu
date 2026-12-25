use Test;

# The statements of a role body run once for each composition, on variables of
# that composition's own (#23736).

plan 12;

role Filled { my @a; my %h; @a.push: 1; %h{%h.elems} = 'v'; for 2..3 { @a.push: $_ }
    method a { @a }; method h { %h } }
class F1 does Filled {}
class F2 does Filled {}
is-deeply F1.a, [1, 2, 3], 'an array the body fills';
is-deeply F2.a, [1, 2, 3], 'and that of the second composition';
F1.a.push: 4;
is-deeply F2.a, [1, 2, 3], 'they are two arrays';
is-deeply F2.h, {0 => 'v'}, 'so are the hashes';

role Counted[$n] { my $c = $n; my &up = { $c++ }; { $c += 10 }; method m { up; up; $c } }
class C1 does Counted[3] {}
class C2 does Counted[7] {}
is (C1.m, C2.m, C1.m), (15, 19, 17), 'a variable that closures write';

role Typed[::T] { my $name = T.^name; my $kind = T ~~ Int ?? 'int' !! 'other'; method t { "$name $kind" } }
class T1 does Typed[Int] {}
class T2 does Typed[Str] {}
is T1.t, 'Int int', 'a type capture in a statement';
is T2.t, 'Str other', 'and of the second composition';

role Sub { my $n = 0; sub inc { $n++ }; inc; inc; method n { $n } }
class S1 does Sub {}
class S2 does Sub {}
is S1.n, 2, 'a sub of the body called by the body';
is S2.n, 2, 'and in the second composition';

role Term { my \z = 4; my $x = z + 1; method z { z ~ $x } }
class Z1 does Term {}
is Z1.z, '45', 'a sigilless variable of the body';

my @log;
role Outer { @log.push: 'body'; method o { @log.elems } }
class O1 does Outer {}
is-deeply @log, ['body'], 'a statement that changes a variable outside';
my $mixed = 5 but Outer;
is $mixed.o, 2, 'and once more for a mixin';
