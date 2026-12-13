use Test;

# A custom attribute trait sees CORE's `is rw` written before it: the
# Attribute it gets answers `.rw` True, in the trait and in the role's
# `compose` (Trait::Enum adds its writer candidates only for an rw attribute).

plan 4;

my @seen;
role Watch { method compose(Mu $package) { @seen.push: 'compose ' ~ self.rw; callsame } }
multi sub trait_mod:<is>(Attribute:D $attr, :$watched!) {
    @seen.push: 'trait ' ~ $attr.rw;
    $attr does Watch;
}
class C { has $.a is rw is watched; has $.b is watched }
is @seen.grep(/^trait/).head, 'trait True', 'the trait sees is rw';
ok @seen.grep('compose True'), 'compose sees is rw';
ok @seen.grep('compose False'), 'an attribute without is rw is not rw';
my $c = C.new(a => 1); $c.a = 2;
is $c.a, 2, 'the accessor is still writable';
