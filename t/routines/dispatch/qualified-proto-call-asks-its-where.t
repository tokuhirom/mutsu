use Test;

plan 9;

# A call by a qualified name asks the proto's `where` (#23470).
module M {
    my $limit = 2;
    our proto v($s where { $_ > 2 }) {*}
    multi v($s) { "v $s" }
    our proto low($s where { $_ > $limit }) {*}
    multi low($s) { "low $s" }
    our proto body($s where * > 2) { 'b' ~ {*} }
    multi body($s) { $s }
    our proto typed(Int $s) {*}
    multi typed(Str $s) { "str $s" }

    enum EF (:Sev(1), :Err(2));
    class K { }
    class S {
        has Str %.v{EF};
        has %.k{K};
        method w { %!v{Err} = 'z'; self }
    }
}
my $one = 1;
dies-ok { M::v($one) }, 'a value it refuses';
dies-ok { M::v(1) }, 'a literal';
is M::v(3), 'v 3', 'a value it takes';
dies-ok { M::low(1) }, 'a `where` that reads the module';
is M::low(3), 'low 3', 'and takes the value';
dies-ok { M::body(1) }, 'a proto with a body';

# The key type of an attribute is the module's, wherever it is read.
is M::S.new.w.v{M::Err}, 'z', 'an enum of the module as the key type';
my $s = M::S.new;
$s.k{M::K} = 3;
is $s.k{M::K}, 3, 'a class of the module';
is $s.k.keyof.^name, 'M::K', 'by its full name';
