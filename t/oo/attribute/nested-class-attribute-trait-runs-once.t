use lib 't/lib';
use Test;
use NestedOrdRole;

plan 4;

# A class declared inside code is composed once, at compile time: its
# attribute traits run first, then the bodies of the roles it does, and the
# enclosing code's entries run neither again (#21944).

@*NESTED-ORD-LOG.push: 'start';
for ^2 {
    class C does NestedOrdRole { has $.x is nested-ord(1); }
    @*NESTED-ORD-LOG.push: 'iter';
}
is @*NESTED-ORD-LOG.join(','), 'trait 1,body for C,start,iter,iter',
    'the trait runs once, before the role body, at compile time';

multi sub trait_mod:<is>(Attribute $a, :$writable!) { trait_mod:<is>($a, :rw) }
my @x;
for ^2 {
    class D { has $.x is writable; }
    my $d = D.new(x => 1);
    $d.x = 2;
    @x.push: $d.x;
}
is @x.join(','), '2,2', "a trait's CORE :rw effect survives every entry";

role Hello { method compose(Mu \type) { type.^add_method('hello', method { 'hi' }); callsame } }
multi sub trait_mod:<is>(Attribute $a, :$greeting!) { $*PACKAGE.HOW does Hello }
my @hi;
for ^2 {
    class E { has $.w is greeting; }
    @hi.push: E.new.hello;
}
is @hi.join(','), 'hi,hi', "a trait's HOW compose hook adds its method on every entry";

multi sub trait_mod:<is>(Attribute $a, :$shout!) {
    my $name = $a.name.substr(2);
    $a.package.^add_method("{$name}-loud", method { self."$name"().uc });
}
my @loud;
for ^2 {
    class F { has $.word is shout; }
    @loud.push: F.new(word => 'hey').word-loud;
}
is @loud.join(','), 'HEY,HEY', 'a method a trait added through the MOP is there on every entry';
