use v6;
use Test;

# A parameter of a role is nearer than a variable of its name around the role.
# An `@x` or `%x` was handed to the members without its sigil only, and the
# initial value of an attribute read the outer variable. Identical under raku.

plan 17;

my $x = 5;
my @x = 5;
my %x = a => 5;

role Arr[@x] { method m { @x }; method first { @x[0] }; method inner { { @x }() } }
class A1 does Arr[[1, 2]] { }
is-deeply A1.m, [1, 2], 'an array parameter, in a method';
is A1.first, 1, 'an element of it';
is-deeply A1.inner, [1, 2], 'in a closure of a method';
is-deeply Arr[[3, 4]].new.m, [3, 4], 'a pun of the role';
is-deeply (3 but Arr[[1, 2]]).m, [1, 2], 'a role mixed in with `but`';
class A2 does Arr[[3]] { }
is-deeply (A1.m, A2.m), ([1, 2], [3]), 'two compositions keep their own';

role Hsh[%x] { method m { %x } }
class H1 does Hsh[{b => 2}] { }
is-deeply H1.m, {b => 2}, 'a hash parameter';

role Slurpy[*@x] { method m { @x.List } }
class S1 does Slurpy[1, 2] { }
is-deeply S1.m, (1, 2), 'a slurpy one';

role Named[:@x] { method m { @x } }
class N1 does Named[:x[1, 2]] { }
is-deeply N1.m, [1, 2], 'a named one';

role InSub[@x] { sub f { @x }; method m { f } }
class I1 does InSub[[1, 2]] { }
is-deeply I1.m, [1, 2], 'in a sub of the role';

role InBody[@x] { my $n = @x.elems; method m { $n } }
class B1 does InBody[[1, 2]] { }
is B1.m, 2, 'in a statement of the role';

role Attr[$x] { has $.a = $x }
class D1 does Attr[7] { }
is D1.new.a, 7, 'a scalar, in the initial value of an attribute';
is Attr[8].new.a, 8, 'of a pun';
is (3 but Attr[9]).a, 9, 'of a role mixed in';

role ArrAttr[@x] { has @.a = @x; has $.n = @x.map({ $_ + @x }).sum }
class D2 does ArrAttr[[1, 2]] { }
is-deeply D2.new.a, [1, 2], 'an array there';
is D2.new.n, 7, 'in a closure there';

role Both[::T $x] { method m { $x } }
is (3 but Both[7]).m, 7, 'a parameter that also captures its type, mixed in';
