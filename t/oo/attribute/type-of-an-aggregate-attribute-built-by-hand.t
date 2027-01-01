use Test;

# The `:type` of a `@`/`%` attribute built by hand names its container, not its
# elements (Red's `%!___ID_VALUES___`, `:type(Hash)`).
plan 9;

sub class-with(&build, *%how) {
    my \type = Metamodel::ClassHOW.new_type(:name<Built>);
    my $attr = Attribute.new: |%how, :package(type), :has_accessor;
    $attr.set_build: &build;
    type.^add_attribute: $attr;
    type.^compose;
    type
}

{
    my \C = class-with -> | { {} }, :name<%!h>, :type(Hash);
    my $o = C.new;
    is-deeply $o.h, {}, 'a hash of type Hash starts as what it was built with';
    my $attr = C.^attributes[0];
    $attr.get_value($o).{"x"} = 5;
    is $o.h<x>, 5, 'an element is stored through get_value';
    $attr.get_value($o)<y> = Any;
    ok $o.h<y>:exists, '... also an undefined one';
    $attr.get_value($o)<z> = 6 without $attr.get_value($o)<z>;
    is $o.h<z>, 6, '... and a missing one';
    $attr.set_value($o, {});
    $attr.get_value($o)<w> = 7;
    is-deeply $o.h, { w => 7 }, '... and after set_value';
}
{
    my \C = class-with -> | { {} }, :name<%!h>, :type(Associative);
    my $o = C.new;
    $o.h<a> = 1;
    is-deeply $o.h, { a => 1 }, 'a hash of type Associative';
}
{
    my \C = class-with -> | { [1, 2] }, :name<@!a>, :type(Array);
    my $o = C.new;
    is-deeply $o.a.List, (1, 2), 'an array of type Array is what it was built with';
    $o.a[0] = 'x';
    is-deeply $o.a.List, ('x', 2), '... and takes any element';
}
{
    my \C = class-with -> | { [1, 2] }, :name<@!a>, :type(Positional);
    my $o = C.new;
    $o.a[2] = 3;
    is-deeply $o.a.List, (1, 2, 3), 'an array of type Positional';
}
