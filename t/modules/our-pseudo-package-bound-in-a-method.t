use Test;

# `OUR::` names the package the code is written in, for a `:=` as for a read.

plan 13;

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

package P { package Q { $OUR::z := 3; OUR::{'&' ~ 'w'} := { 4 } } }
is $P::Q::z, 3, 'a scalar bound in a nested package';
is P::Q::<&w>(), 4, '... a code variable under a computed key';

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
