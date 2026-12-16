use Test;

# A method whose body ends in a `BEGIN` answers the BEGIN's value, also when
# its class body declares a `my` lexical (#20022). Such a class body has a
# run-time part, and its methods kept the bodies the parse composed, where
# the BEGIN that already ran answered Nil.

plan 7;

class C1 { my $cv; method get { BEGIN { 42 } } }
is C1.get, 42, 'a tail BEGIN with a bare `my` in the class body';
is C1.new.get, 42, '... called on an instance too';

class C2 { method get { BEGIN { 42 } }; my $cv; }
is C2.get, 42, 'the `my` after the method';

class C3 { my $cv = 3; method get { my $y = 1; BEGIN { 42 } }; method both { $cv ~ '/' ~ self.get } }
is C3.get, 42, 'a BEGIN after another statement';
is C3.both, '3/42', 'a method of the same class still reads the body lexical';

class Ctr { my $n = 10; method inc { $n++ }; method get { $n } }
Ctr.inc; Ctr.inc;
is Ctr.get, 12, 'methods share the class body lexical';

class M { my $x = 1; multi method m(Int) { "i$x" }; multi method m(Str) { "s$x" } }
is M.m(1) ~ M.m('a'), 'i1s1', 'multi methods read the class body lexical';
