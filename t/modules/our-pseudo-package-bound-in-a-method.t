use Test;

# `OUR::` names the package the code is written in, for a `:=` as for a read.

plan 9;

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
