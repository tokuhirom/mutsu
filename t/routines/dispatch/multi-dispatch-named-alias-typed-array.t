use Test;

# A typed named parameter whose sigil is on an alias (`Str :f(:@foo)`,
# `Str :fooo(:f(:@foo))`) constrains the elements of the array during
# multi dispatch, as it does when a sub binds it (Getopt::Long's
# `multi main(*@, Str :fooo(:f(:@foo)), Bool :$bar)`).

plan 5;

multi m(*@, Str :fooo(:f(:@foo)), Bool :$bar) { "m1 " ~ @foo.join(",") }
multi m(*@, Bool :$a!, Bool :$c!) { "m2" }

is m('baz', :bar, :foo(Array[Str].new(<x y>))), 'm1 x,y', 'the innermost alias name';
is m(:f(Array[Str].new(<z>))), 'm1 z', 'the middle alias name';
is m(:fooo(Array[Str].new(<w>))), 'm1 w', 'the outer name';
is m(:a, :c), 'm2', 'the other candidate still applies';

multi n(Str :f(:@foo)) { "str" }
multi n(Int :f(:@foo)) { "int" }
is n(:foo(Array[Int].new(1, 2))), 'int', 'the element type selects the candidate';
