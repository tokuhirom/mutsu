use Test;

# A constant initialized with a bare type name is a type alias: it computes
# nothing, so it is no effect of the BEGIN-time prologue and does not hold a
# later computed constant there. That constant runs at parse time, before the
# unit's run assigns @a (#20617). Outputs checked against rakudo 2026.11.

plan 5;

class D { }
constant E = D;
enum Col <red green>;
constant K = Col;
role R { }
constant RR = R;
constant I = Int;
class C { constant S = C; method s { S } }

my @a = 1, 2;
sub i { constant M = @a.elems; M }
is i(), 0, 'a constant after type-alias constants is computed at parse time';

is E.^name, 'D', 'an alias of a class';
is K.^name, 'Col', 'an alias of an enum';
is RR.^name, 'R', 'an alias of a role';
is C.s.^name, 'C', 'an alias of the package being declared';
