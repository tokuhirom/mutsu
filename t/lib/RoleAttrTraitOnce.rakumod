# Fixture for t/oo/role/role-body-attr-trait-runs-once.t (#21473): a role with
# a body (a lexical) and a custom attribute trait exported next to it.
unit module RoleAttrTraitOnce;

our @seen;

role WithBody is export {
    my @unused;
    method touch() { @unused.elems }
}

multi sub trait_mod:<is>(Attribute $attr, :$tagged!) is export {
    @seen.push: $tagged.WHAT.^name;
}
