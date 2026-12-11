use Test;

# A statement in a class body nested in another class body reaches an `our`
# variable of the outer class by its bare name, as the outer body's lexical
# alias of the package variable: an assignment writes the outer class's
# variable, not a new one of the inner class (#21009). Checked against rakudo.

plan 8;

class A { our @n = 5; class N { @n = 1, 2 } }
is-deeply @A::n, [1, 2], 'an array assignment writes the outer class variable';

class H { our %n = a => 5; class N { %n = b => 1 } }
is-deeply %H::n, {b => 1}, 'so does a hash assignment';

class S { our $n = 5; class N { $n = 1 } }
is $S::n, 1, 'and a scalar assignment';

class D { our @n = 5; class N { class M { @n = 1, 2 } } }
is-deeply @D::n, [1, 2], 'two bodies deep';

class O { our @n = 5; class N { our @n = 9; @n = 3 } }
is-deeply @O::n, [5], 'an inner our of the same name hides the outer one';
is-deeply @O::N::n, [3], 'and takes the assignment';

my @n = 0;
class L { our @n = 5; class N { @n = 1, 2 } }
is-deeply @L::n, [1, 2], 'the outer our hides a program lexical of the name';
is-deeply @n, [0], 'which keeps its value';
