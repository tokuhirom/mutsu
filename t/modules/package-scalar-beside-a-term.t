use Test;

# `$P::x` is the variable of the package, never its constant, enum value or
# class `P::x` (#24951).

plan 18;

module M {
    constant c = 4;
    enum E <a b>;
    class C { }
}
nok $M::c.defined, 'a constant is no scalar';
nok $M::a.defined, 'nor is an enum value';
nok $M::E::b.defined, '... under its enum';
nok $M::C ~~ M::C, 'nor is a class';
is M::c, 4, 'the constant is a term';
is M::E::b, 'b', 'so is the enum value';

module W { constant c = 4; constant d = 5; constant e = 6; constant f = 7 }
$W::c = 9;
is $W::c, 9, 'the scalar takes a value';
is W::c, 4, '... and leaves the constant alone';
$W::d[1] = 3;
is-deeply $W::d, [Any, 3], 'an element of the scalar makes an array';
is W::d, 5, '... beside the constant';
$W::e //= 8;
is $W::e, 8, '//= sees no value in the scalar';
sub fill($x is rw) { $x = 7 }
module R { constant c = 4 }
fill($R::c);
is $R::c, 7, 'an rw parameter writes the scalar';
is R::c, 4, '... and not the constant';

module K { constant c = 4 }
my $seen = $K::c;
is-deeply K::.keys.list, ('c',), 'reading the scalar declares none';

enum F <x y>;
$F::x = 4;
is $F::x, 4, 'a scalar beside an enum value';
is F::x, 'x', '... and the enum value';
nok (@F::y).elems > 0 && (@F::y)[0] ~~ F, 'an array is no enum value';
is x, 'x', 'the short name is the enum value';
