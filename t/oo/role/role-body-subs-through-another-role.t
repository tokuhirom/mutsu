use Test;

# Every class has its own copy of a role body's variables, and so of the subs
# that close over them, also when it gets the role through another role.

plan 9;

role R {
    my $c = 0;
    sub add($n) { my $f = { $c += $n }; $f(); $c }
    method m { my $r = add(1); $r }
    method code { &add }
}
role Q[$p] does R { }
role T[::U] does R { }
role Z does R { }
class A does Q[3] { }
class B does Q[4] { }
class C does T[Int] { }
class D does Z { }
class E does R { }

my %last;
for ^400 {
    %last<A> = A.m;
    if $_ %% 50 { %last{.^name} = .m for B, C, D, E }
}
is %last<A>, 400, 'a parametric role around it';
is %last{$_}, 8, "$_ counts on its own" for <B C D E>;
is A.code.(1), 401, 'the sub called from outside';
is B.code.(1), 9, 'and the one of another class';

class Own does Z { sub add($n) { "own$n" }; method o { add(2) } }
is Own.m, 1, 'the role calls its own sub';
is Own.o, 'own2', 'and the class its own';
