use Test;

# #22144: a parametric role's attribute trait that mixes a `compose` hook
# into the Attribute (AttrX::Mooish's clearer/predicate) runs that hook for
# the composing class, as for a plain role.

plan 5;

my role HelperAttr {
    method compose(Mu \type) {
        callsame;
        my $name = self.name.substr(2);
        type.^add_method("has-$name", my method () { True });
    }
}
multi trait_mod:<is>(Attribute:D $a, :$helped!) { $a does HelperAttr }

my role R[::T] { has T $.v is helped; }
my class C does R[Int] { }
ok C.^method_table<has-v>:exists, 'the hook adds its method to the class';
ok C.new.has-v, 'the added method is callable';
ok C.new(v => 3).v == 3, 'the attribute still works';

my role P { has $.w is helped; }
my class D does P { }
ok D.new.has-w, 'a plain role runs the hook as before';

my class E does R[Str] { }
ok E.new.has-v, 'each composition runs the hook';
