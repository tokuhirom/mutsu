use v6.d;
use Test;

# A `my` type that a block of a module declares is the block's own; the module
# keeps its type of the same name (#25414).

plan 3;

module MM {
    class K { method o { 'outer' } }
    class E { method o { 'outer' } }
    class S { method o { 'outer' } }
    class R { method o { 'outer' } }
    sub f { K.o ~ E.o ~ S.o ~ R.o }
    my @got;
    {
        my class K { method o { 'inner' }; method p { K.o ~ MM::K.o } }
        my K $k .= new;
        my K @a = K.new;
        sub param(K $q) { $q.o }
        sub ret(--> K) { K.new }
        my class V { has K $.k .= new }
        my class C is K { }
        @got.push: K.o, $k.o, @a[0].o, param(K.new), ret().o, V.new.k.o, C.o;
        @got.push: K.p, MM::K.o, MM::K.new.o, f(), K ~~ MM::K;
        my MM::K $z .= new;
        @got.push: $z.o;
    }
    for ^2 {
        my class K { method o { 'loop' } }
        @got.push: K.o ~ MM::K.o;
    }
    {
        my role R { method o { 'role' } }
        my class U does R { }
        my R $r = U.new;
        sub role-param(R $q) { $q.o }
        @got.push: R.o, $r.o, role-param($r), MM::R.o;
    }
    {
        my enum E <x1 y1>;
        my E $e = x1;
        sub enum-param(E $q) { $q }
        @got.push: $e.Str, enum-param(y1).Str, MM::E.o;
    }
    {
        my subset S of Int;
        my S $s = 3;
        sub subset-param(S $q) { $q }
        @got.push: $s, subset-param(4), MM::S.o;
    }
    @got.push: K.o, E.o, S.o, R.o, f();
    our $result = @got.join(' ');
}

my $expected = (
    |('inner' xx 7), 'innerouter', 'outer', 'outer', 'outer' x 4, 'False', 'outer',
    'loopouter', 'loopouter',
    'role', 'role', 'role', 'outer',
    'x1', 'y1', 'outer',
    '3', '4', 'outer',
    |('outer' xx 4), 'outer' x 4,
).join(' ');

is $MM::result, $expected, 'in a block of a module';

EVAL q:to/END/;
    unit module MU;
    class K { method o { 'outer' } }
    class E { method o { 'outer' } }
    class S { method o { 'outer' } }
    class R { method o { 'outer' } }
    sub f { K.o ~ E.o ~ S.o ~ R.o }
    my @got;
    {
        my class K { method o { 'inner' }; method p { K.o ~ MU::K.o } }
        my K $k .= new;
        my K @a = K.new;
        sub param(K $q) { $q.o }
        sub ret(--> K) { K.new }
        my class V { has K $.k .= new }
        my class C is K { }
        @got.push: K.o, $k.o, @a[0].o, param(K.new), ret().o, V.new.k.o, C.o;
        @got.push: K.p, MU::K.o, MU::K.new.o, f(), K ~~ MU::K;
        my MU::K $z .= new;
        @got.push: $z.o;
    }
    for ^2 {
        my class K { method o { 'loop' } }
        @got.push: K.o ~ MU::K.o;
    }
    {
        my role R { method o { 'role' } }
        my class U does R { }
        my R $r = U.new;
        sub role-param(R $q) { $q.o }
        @got.push: R.o, $r.o, role-param($r), MU::R.o;
    }
    {
        my enum E <x1 y1>;
        my E $e = x1;
        sub enum-param(E $q) { $q }
        @got.push: $e.Str, enum-param(y1).Str, MU::E.o;
    }
    {
        my subset S of Int;
        my S $s = 3;
        sub subset-param(S $q) { $q }
        @got.push: $s, subset-param(4), MU::S.o;
    }
    @got.push: K.o, E.o, S.o, R.o, f();
    our $result = @got.join(' ');
    END
is $MU::result, $expected, 'in a block of a unit module';

# An attribute is checked against the type of the scope that declares it.
EVAL q:to/END/;
    unit module MA;
    class K { }
    class Sub1 is K { }
    class H { has K $.k is rw; method s { $!k = Sub1.new; $!k.^name } }
    our $result;
    {
        my class K { }
        my $h = H.new;
        $result = $h.s;
        $h.k = Sub1.new;
        $result ~= ' ' ~ $h.k.^name;
    }
    END
is $MA::result, 'MA::Sub1 MA::Sub1', 'a typed attribute where a block hides the type';
