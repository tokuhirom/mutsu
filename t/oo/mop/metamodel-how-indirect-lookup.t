use Test;

# An indirect name finds every core metamodel class or role under its
# `Metamodel::X` alias, as the literal name does. Getopt::Long tests
# `$type.HOW ~~ ::("Metamodel::CoercionHOW")` to convert `Foo(Str)` options.
plan 7;

for <CoercionHOW DefiniteHOW NativeHOW GenericHOW EnumHOW> -> $how {
    is ::("Metamodel::$how").^name, "Perl6::Metamodel::$how", "::('Metamodel::$how')";
}

class Foo { has $.v; method COERCE(Int(Str) $v) { Foo.new(:$v) } }
my $type = sub (Foo(Str) :$foo) { }.signature.params[0].type;
ok $type.HOW ~~ ::("Metamodel::CoercionHOW"), 'a coercion type HOW matches the indirect name';
ok ::("Metamodel::NoSuchHOW") ~~ Failure, 'an unknown metamodel name still fails';
