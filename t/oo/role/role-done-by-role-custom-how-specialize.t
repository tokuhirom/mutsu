use Test;

plan 4;

# A role reached through another role is specialized onto the class too,
# so a `specialize` mixed into its HOW runs (#21793).

role Marker { method marked(Mu) { True } }
role SpecHOW {
    method specialize(Mu \r, Mu:U \obj, |c) {
        obj.HOW does Marker unless obj.HOW ~~ Marker;
        nextsame
    }
}
role G { }
BEGIN G.HOW does SpecHOW;
role T does G { }
class C does T { }
class D does G { }

ok C.HOW ~~ Marker, 'specialize of a role done by a role runs for the class';
ok D.HOW ~~ Marker, 'specialize of a directly done role runs for the class';
ok C.^marked, 'the class HOW has the mixed-in method';
ok C ~~ G, 'the class does the inner role';
