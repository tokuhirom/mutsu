use v6;
use Test;

# Composing a role into a class makes a type of its own there, which
# `.^concretization` and `.^mro(:concretizations)` answer.

plan 28;

role R { has $.a; method m { 1 } }
role S does R { }
role P[::T] { }
class C does R { }
class D does R { }
class E is C { }
class F does S { }
class G does P[Int] does P[Str] { }
class N { }

{
    my $r = C.^concretization(R);
    is $r.^name, 'R', 'a concretization is named like its role';
    is $r.HOW.^name.subst('Perl6::'), 'Metamodel::ConcreteRoleHOW', '... and has a metaclass of its own';
    nok $r === R, '... and is not the role';
    ok $r === C.^concretization(R), '... but the same type each time';
    nok $r === D.^concretization(R), 'another class has another one';
    ok $r === E.^concretization(R), 'a subclass answers that of its parent';
    dies-ok { E.^concretization(R, :local) }, '... but not with :local';
    ok $r ~~ R, 'it does the role';
    # Rakudo cannot smartmatch against such a type, so ask the metamodel.
    my &is-type = { Metamodel::Primitives.is_type($^object, $^type) };
    ok is-type(C, $r), 'the class is of that type';
    ok is-type(C.new(a => 1), $r), '... and so is an object of it';
    nok is-type(D, $r), '... but not another class doing the role';
    nok is-type(R, $r), '... nor the role itself';
    is-deeply $r.^roles.map(*.^name).List, ('R',), '... which is its role';
    is-deeply $r.^methods(:local).map(*.name).grep('m').List, ('m',), 'it has the methods of the role';
    is-deeply $r.^attributes.map(*.name).List, ('$!a',), '... and the attributes';
}
{
    my $s = F.^concretization(S);
    my $r = F.^concretization(R);
    is $r.^name, 'R', 'a role done by a role';
    ok $s.^concretization(R) === $r, '... is found from its concretization too';
    is-deeply $s.^roles.map(*.^name).List, ('S', 'R'), '... whose roles are both';
}
{
    my $i = G.^concretization(P[Int]);
    is $i.HOW.^name.subst('Perl6::'), 'Metamodel::ConcreteRoleHOW', 'a role with a type argument';
    nok $i === P[Int], '... is not the role with that argument';
    nok $i === G.^concretization(P[Str]), '... and differs from the one with another';
}
{
    my @mro = E.^mro(:concretizations);
    is-deeply @mro.map(*.^name).List, <E C R Any Mu>, '.^mro(:concretizations)';
    ok @mro[2] === C.^concretization(R), '... lists the same type';
    ok E.^mro(:roles)[2] === R, '.^mro(:roles) lists the role';
    ok C.^roles[0] === R, '... as .^roles does';
}
{
    throws-like { N.^concretization(R) }, X::AdHoc, message => 'No concretization found for R',
        'a class that does not do the role';
    my $o = 5 but R;
    is $o.^concretization(R).^name, 'R', 'a role mixed into a value';
    nok $o.^concretization(R) === R, '... has a type of its own';
}
