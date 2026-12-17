# A multi method whose candidates carry `where` clauses: the winner binds on the
# fast binder once the dispatch has checked its clauses, and a clause that only
# compares an Int with an Int literal is answered without running it. Neither
# changes which candidate wins, how often a clause runs, or `$/` for a regex.
use Test;
plan 12;
my $c = 0;
class K {
    multi method m(Int $x where * > 0) { "pos $x" }
    multi method m(Int $x where 0 > *) { "neg $x" }
    multi method m(Int $x) { "zero" }
    multi method s(Str $s where /^(\d+)$/) { "digits $0" }
    multi method s(Str $s) { "other" }
    multi method e(Int $x where { $c++; $_ %% 2 }) { "even" }
    multi method e(Int $x) { "odd" }
    multi method b(Int $x where * >= 10, Int $y where * != 3) { "both" }
    multi method b(Int $x, Int $y) { "not" }
}
my $k = K.new;
is (^7).map({ $k.m($_ - 3) }).join(","), "neg -3,neg -2,neg -1,zero,pos 1,pos 2,pos 3", 'curried Int comparisons pick the candidate';
is $k.m(2**70), "pos 1180591620717411303424", 'a big Int takes the general check';
is $k.s("42"), "digits 42", 'a regex where still sets $/ for the body';
is $k.s("x"), "other", 'regex where fails over';
$c = 0; my @r = (^6).map({ $k.e($_) }); is @r.join(","), "even,odd,even,odd,even,odd", 'block where';
is $c, 6, 'a block where runs once per call';
is $k.b(10, 4), "both", 'two where params, both hold';
is $k.b(10, 3), "not", 'second where fails';
is $k.b(9, 4), "not", 'first where fails';
sub f(Int $x where * <= 5) { $x }
is f(5), 5, 'a sub where at its bound';
throws-like { f(6) }, X::TypeCheck::Binding::Parameter, 'a sub where still refuses';
{
    sub infix:«>»(Int $a, Int $b) is default { $a < $b }
    class L { multi method m(Int $x where * > 0) { "gt" }; multi method m(Int $x) { "else" } }
    is L.new.m(-1), "gt", 'a user infix:<> > is honoured';
}
