use v6;
use Test;

# Methods an enum's type object and members answer, and the flags of
# hand-made parameters and of routines (#24812).

plan 14;

enum A <x y>;
is-deeply A.Range, -Inf^..^Inf, 'an enum of integers has the range of Int';
throws-like { x.Range }, X::Parameter::InvalidConcreteness, 'a member has none';
is A.CALL-ME(1), y, 'CALL-ME of the type looks the value up';
is x.CALL-ME(1), y, 'and of a member';
throws-like { A.CALL-ME }, Exception, 'CALL-ME needs an argument',
    message => /'expected 2 arguments but got 1'/;
throws-like { x++ }, X::Multi::NoMatch, 'a member can not be incremented', message => /'A'/;
my $v = x;
$v++;
is $v, 1, 'a variable that holds one can';

is Parameter.new(:name<$a>, :named).raku, ':$a', 'a named parameter';
ok Parameter.new(:name<$a>, :named).optional, 'is optional';
is Parameter.new(:name<$a>, :named, :mandatory).raku, ':$a!', 'unless it is mandatory';

multi f(Int) { }
sub g { }
class M { method m { } }
is-deeply &f.candidates[0].multi, True, 'a candidate is multi';
is-deeply &f.multi, 0, 'its dispatcher is not';
is-deeply &g.multi, 0, 'nor is a plain sub';
is-deeply M.^lookup('m').multi, 0, 'nor a plain method';
