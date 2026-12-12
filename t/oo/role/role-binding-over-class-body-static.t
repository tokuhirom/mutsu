use Test;

plan 5;

# A role declared inside a class body sees the class's `my` statics, but its
# own type parameters are closer: a method composed from the role reads the
# role's binding, whether the role is mixed in (`but`) or composed (`does`).

class C {
    my \n = "static";
    my $v = "class-static";
    my role R[\n] { method v { n } }
    my \T = Str;
    my role TyR[::T] { method t { T.^name } }
    class K does R[42] { }
    method k { K.new.v }
    method mixed { self.new but R[7] }
    method typed { self.new but TyR[Int] }
    method static { $v }
    method sees-static { self.new but role { method s { $v } } }
}

is C.k, 42, 'a composed role method reads its parameter over a class static';
is C::K.new.v, 42, 'the same through the nested class';
is C.mixed.v, 7, 'a mixed-in role method reads its parameter';
is C.typed.t, 'Int', 'a type parameter is closer than a class static';
is C.sees-static.s, 'class-static', 'a role body still sees the class statics';
