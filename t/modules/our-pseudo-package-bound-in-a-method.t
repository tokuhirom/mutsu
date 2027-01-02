use Test;

# `OUR::` names the package the code is written in, for a `:=` as for a read.

plan 20;

class C1 { method a { &OUR::v := { 12 }; OUR::<&v>() } }
is C1.a, 12, 'a code variable bound in a method';
is C1::<&v>(), 12, '... is in the stash of the class';

class C2 { method a { $OUR::v := 13; OUR::<$v> } }
is C2.a, 13, 'a scalar bound in a method';
is $C2::v, 13, '... is in the stash of the class';

class C3 { method a { OUR::{'$' ~ 'v'} := 14; $OUR::v } }
is C3.a, 14, 'a computed key bound in a method';
is $C3::v, 14, '... is in the stash of the class';

role R { method a { $OUR::v := 15; OUR::<$v> } }
class D does R { }
is D.a, 15, 'a scalar bound in a method of a role';

package P { package Inner { $OUR::z := 3; OUR::{'&' ~ 'w'} := { 4 } } }
is $P::Inner::z, 3, 'a scalar bound in a nested package';
is P::Inner::<&w>(), 4, '... a code variable under a computed key';

our &both = { 1 };
class C4 {
    our &both = { 2 };
    method read { &OUR::both() }
    method bind { &OUR::both := { 45 }; &OUR::both() }
}
is C4.read, 2, '`&OUR::f()` beside an `our &f` of the file calls the one of the class';
is C4.bind, 45, '... also after a `:=` to it';
is both(), 1, '... which leaves the one of the file alone';

class C5 { method bind { &OUR::both := { 46 }; &OUR::both() } }
is C5.bind, 46, 'a class that declares none gets one by the `:=`';

package P2 {
    our &v = { 61 };
    our sub bind { &OUR::v := { 63 }; 1 }
    our sub read { &OUR::v() }
    our sub nested { sub inner { (1,).map({ &OUR::v() }).join }; inner() }
}
P2::bind();
is P2::read(), 63, 'a `:=` in one sub of a package is seen in another';
is P2::nested(), '63', '... and in a block of a sub in a sub';

role R2 {
    method bind { sub inner { &OUR::w := { 43 }; 1 }; inner() }
    method bound { OUR::<&w>.defined }
}
class D2 does R2 { my &w = { 46 } }
nok D2.bound, 'a class with a `my` variable of the name';
D2.bind;
ok D2.bound, '... after a `:=` in a sub of a method of its role';

role R3 {
    method bind { %OUR::h := { z => 38 }; 1 }
    method in-closure { -> { OUR::<%h>.raku } }
    method in-default($z = OUR::<%h>.raku) { $z }
    method in-block { (1,).map({ EVAL(Q｢%OUR::h<z>｣) }).join }
}
class D3 does R3 { my %h = a => 1 }
D3.bind;
is D3.in-closure.(), '{:z(38)}', 'a closure in a method of a role reads what another method bound';
is D3.in-default, '{:z(38)}', '... a default of a parameter';
is D3.in-block, '38', '... an EVAL in a block';
