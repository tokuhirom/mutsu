use Test;

# A typed named alias whose sigil lives on the alias (`Int :f(:@foo)`)
# checks its argument's element type, as `Int :@foo` does, not the whole
# value against `Int` (#21287).

plan 7;

sub s(Int :f(:@foo)) { @foo }
is-deeply s(:foo(Array[Int].new(1, 2))), Array[Int].new(1, 2), 'the alias key binds a typed array';
is-deeply s(:f(Array[Int].new(3))), Array[Int].new(3), 'the outer key binds it too';
throws-like { s(:foo(Array[Str].new('a'))) }, X::TypeCheck::Binding::Parameter,
    message => /'@foo'/, 'a wrong element type is refused, named after the alias';
throws-like { s(:foo([1, 2])) }, X::TypeCheck::Binding::Parameter,
    'an untyped array is refused as for Int :@foo';

sub h(Int :f(:%foo)) { %foo }
is-deeply h(:foo(Hash[Int].new((a => 1)))), Hash[Int].new((a => 1)), 'a typed hash alias';

sub sc(Int :f(:$foo)) { $foo }
is sc(:foo(3)), 3, 'a scalar alias still checks the value itself';
throws-like { sc(:foo('x')) }, X::TypeCheck::Binding::Parameter, 'and refuses a Str';
