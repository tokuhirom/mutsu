use Test;

# Qwiratry: an enum key called `self` does not hide the invocant.

plan 8;

enum Sector <self other>;

class C {
    has $.k = 7;
    method direct { self.k }
    method mapped { (1,).map({ self.k }).List }
    method stored { my &f = -> { self }; f().k }
    method block { my $f = { self }; $f().k }
    method inner { sub g { self.k }; g() }
    method attribute { (1,).map({ $.k }).List }
    method other { other }
}

my $c = C.new;
is $c.direct, 7, 'in the method itself';
is-deeply $c.mapped, (7,), 'in a block passed on';
is $c.stored, 7, 'in a pointy block';
is $c.block, 7, 'in a stored block';
is $c.inner, 7, 'in a sub of the method';
is-deeply $c.attribute, (7,), 'behind $.k';
is-deeply $c.other, Sector::other, 'another key is still the key';
is-deeply self, Sector::self, 'outside a method the word is the key';
