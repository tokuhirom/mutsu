use v6;
use Test;

# An undeclared variable whose name is close to a type's gets that type as a
# suggestion, whatever its case; a class `Foo` is no `@Foo`.

plan 6;

for (
    'say $DISTRO'               => 'Distro',
    'say $KERNEL'               => 'Kernel',
    'class Foo { }; say $FOO'   => 'Foo',
    'class Foo { }; say $foo'   => 'Foo',
    'class Foobar { }; $FOOBAR' => 'Foobar',
    'class Foo { }; say @Foo'   => 'Foo',
) -> (:key($code), :value($type)) {
    throws-like $code, X::Undeclared, message => /"Did you mean '$type'?"/, $code;
}
