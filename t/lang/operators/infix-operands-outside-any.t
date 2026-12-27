use Test;

# `Mu`, `Junction` and the classes declared `is Mu` are not `Any`, which the
# string comparisons, `===`, `x` and the range operators take.

plan 32;

class Bare is Mu { }
class Texty is Mu { method Str { "x" } }

throws-like { Mu eq "a" },          X::Multi::NoMatch, 'Mu eq "a"';
throws-like { "a" ne Mu },          X::Multi::NoMatch, '"a" ne Mu';
throws-like { Mu lt 1 },            X::Multi::NoMatch, 'Mu lt 1';
throws-like { 1 gt Mu },            X::Multi::NoMatch, '1 gt Mu';
throws-like { Mu le 1 },            X::Multi::NoMatch, 'Mu le 1';
throws-like { 1 ge Mu },            X::Multi::NoMatch, '1 ge Mu';
throws-like { Mu leg 1 },           X::Multi::NoMatch, 'Mu leg 1';
throws-like { Mu x 3 },             X::Multi::NoMatch, 'Mu x 3';
throws-like { Mu .. 1 },            X::Multi::NoMatch, 'Mu .. 1';
throws-like { 1 ..^ Mu },           X::Multi::NoMatch, '1 ..^ Mu';
throws-like { 3 === Mu },           X::Multi::NoMatch, '3 === Mu';
throws-like { 3 !=== Mu },          X::Multi::NoMatch, '3 !=== Mu';
throws-like { (1|2) === Mu },       X::Multi::NoMatch, 'a junction beside Mu';
throws-like { Junction eq "a" },    X::Multi::NoMatch, 'the type Junction';
throws-like { [eq] Mu, 1 },         X::Multi::NoMatch, '[eq] Mu, 1';
throws-like { ((Mu, 1) Zeq (1, 2)).eager }, X::Multi::NoMatch, 'Zeq';
throws-like { infix:<===>(Mu, 1) }, X::Multi::NoMatch, 'infix:<===> as a routine';
throws-like { Bare.new eq 3 },      X::Multi::NoMatch, 'an object of a class that is Mu, eq';
throws-like { Bare.new === 3 },     X::Multi::NoMatch, '===';
throws-like { Bare.new .. 1 },      X::Multi::NoMatch, '..';
throws-like { Texty.new x 2 },      X::Multi::NoMatch, 'x';

ok Mu === Mu,              'two type objects are compared: Mu === Mu';
nok Bare === Mu,           'Bare === Mu';
ok Mu !=== Int,            'Mu !=== Int';
ok Bare === Bare,          'Bare === Bare';
is Texty.new ~ "a", "xa",  '~ takes any object';
ok Mu =:= Mu,              'Mu =:= Mu';
ok (1|2) === 2,            'a junction still threads';
ok (1|2) eq "2",           'through eq too';
nok Any === 3,             'Any is compared';
{
    my $o = Bare.new;
    ok $o =:= $o,          'an object of such a class with =:=';
    my $r = "a".."c";
    is $r.elems, 3,        'a range of strings';
}
