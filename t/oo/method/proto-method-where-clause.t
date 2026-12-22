use v6;
use Test;

# A `{*}`-only proto method with a `where` clause binds its signature, as
# rakudo does: the clause runs and a failing one rejects the call (#23033).
# Without a `where`, the proto's nominal types are not checked.

plan 6;

class E { proto method m(Int $x where { $x > 5 }) {*}; multi method m(Int $x) { "in $x" } }
is E.m(7), 'in 7', 'a value the where clause accepts reaches the candidate';
throws-like { E.m(1) }, X::TypeCheck::Binding::Parameter,
    message => /'expected anonymous constraint to be met'/,
    'a value the where clause rejects is a binding error';

class H { proto method m(Int $x where { True }) {*}; multi method m($x) { 'H in' } }
throws-like { H.m("s") }, X::TypeCheck::Binding::Parameter,
    'with a where clause the nominal type is checked too';

class F { proto method m(Int $x) {*}; multi method m($x) { 'F in' } }
is F.m("s"), 'F in', 'without a where clause the proto signature is not bound';

class J { proto method m($x, $y where { $y > 1 }) {*}; multi method m($x, $y) { 'J in' } }
throws-like { J.m(1, 0) }, X::TypeCheck::Binding::Parameter, message => /'$y'/,
    'the clause of a later parameter is checked';

my $seen = 0;
class C { proto method m(Int $x where { $seen++; True }) {*}; multi method m(Int $x) { } }
C.m(1);
is $seen, 1, "the where clause's write to an outer variable persists";
