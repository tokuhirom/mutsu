use Test;

# A public attribute of an `is rw` class is rw, also when it carries a custom
# trait: the Attribute object the trait handler gets (and `^attributes` serves
# back) answers `.rw` True, as on rakudo (#22512, Red's `model X is rw { has
# Int $.int is column }`).

plan 5;

my @seen;
multi sub trait_mod:<is>(Attribute $a, :$keep!) { @seen.push: $a }

class C is rw {
    has $.x is keep;
    has $.y;
}

ok @seen[0].rw, 'the trait handler sees an rw attribute';
ok C.^attributes[0] === @seen[0], '^attributes serves the same object';
is C.^attributes.map(*.rw).List, (True, True), 'every public attribute is rw';

my $c = C.new;
$c.x = 5;
is $c.x, 5, 'the attribute with the trait is assignable';

class D {
    has $.x is keep;
}
nok @seen[1].rw, 'an attribute of a class that is not rw stays read-only';
