use Test;

# `Foo:D` is of what `Foo` names where it is written: the constant of a
# package, also when the program has a type of that name.

plan 12;

class Foo { }
subset Bar of Int where * > 1;

module MA {
    my constant Foo = Str;
    our constant Bar = Str;
    our sub defined-foo($x) { $x ~~ Foo:D }
    our sub defined-bar($x) { $x ~~ Bar:D }
    our sub in-block($x) { my &c = { $x ~~ Foo:D }; c() }
    our sub name() { Foo:D.^name }
    module In { our sub undefined-foo($x) { $x ~~ Foo:U } }
}
class CC {
    constant Foo = Int;
    method defined-foo($x) { $x ~~ Foo:D }
}
sub defined-foo($x) { $x ~~ Foo:D }

sub always($want, $what, &code) {
    my $wrong = 0;
    for ^300 {
        defined-foo("a");
        $wrong++ unless code() eqv $want;
    }
    is $wrong, 0, $what;
}

always True,  'a Str is the Foo:D of the module', { MA::defined-foo("a") };
always False, 'an instance of the class is not', { MA::defined-foo(Foo.new) };
always True,  '... but it is the Foo:D of the program', { defined-foo(Foo.new) };
always False, 'and a Str is not', { defined-foo("a") };
always True,  'a constant beside a subset', { MA::defined-bar("x") };
always False, '... does not ask the subset', { MA::defined-bar(3) };
always True,  'in a block', { MA::in-block("a") };
always 'Str:D', 'the name', { MA::name() };
always True,  ':U in a package inside', { MA::In::undefined-foo(Str) };
always False, '... not of the class', { MA::In::undefined-foo(Foo) };
always True,  'the constant of a class', { CC.defined-foo(3) };
always False, '... is no Str', { CC.defined-foo("a") };
