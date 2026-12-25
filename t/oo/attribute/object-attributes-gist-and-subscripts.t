use Test;

# An odd list for a hash attribute, a user `raku` under `.gist`, `callsame`
# and submethods under `.*`, and objects as subscripts.

plan 5;

subtest 'an odd list is no hash' => {
    plan 8;
    my class A { has %.x is rw }
    throws-like { A.new(x => (1, 2, 3)) }, X::Hash::Store::OddNumber, 'in .new';
    throws-like { A.new(x => ("a" => 1, "b")) }, X::Hash::Store::OddNumber, 'after a Pair';
    my $a = A.new;
    throws-like { $a.x = 1, 2, 3 }, X::Hash::Store::OddNumber, 'through an accessor';
    my class B { has %.x = (1, 2, 3) }
    throws-like { B.new }, X::Hash::Store::OddNumber, 'as the initializer';
    is-deeply A.new(x => ("a" => 1, "b", 2)).x, %(a => 1, b => 2), 'a Pair and a key with its value';
    is-deeply A.new(x => ()).x, %(), 'an empty list';
    is-deeply A.new(x => ({ a => 1 },)).x, %(a => 1), 'a list of a hash';
    my class C { has %.x is BagHash }
    is C.new(x => (1, 2, 3)).x.elems, 3, 'a BagHash takes any list';
}

subtest 'the default gist is the raku' => {
    plan 6;
    my class A { has $.x; method raku { "P" } }
    is A.new.gist, 'P', 'of an object';
    is [A.new].gist, '[P]', 'in an array';
    my role R { method raku { "R" } }
    my class B does R { }
    my class C is B { }
    is C.new.gist, 'R', 'from a role of a parent';
    my class D is A { method gist { "g" } }
    is D.new.gist, 'g', 'an own gist is used';
    is D.new.raku, 'P', 'and leaves raku alone';
    my class H is Hash { method raku { "P" } }
    is H.new.gist, '{}', 'a Hash subclass shows its contents';
}

subtest 'callsame and submethods under .* and .+' => {
    plan 9;
    my class A { method m { "A" }; method n($x) { "A$x" }; submethod s { "A" } }
    my class B is A {
        method m { "B" ~ callsame }
        method n($x) { "B$x" ~ callwith($x + 1) }
        submethod s { "B" }
    }
    my class C is B { method m { "C" ~ callsame } }
    is-deeply B.new.*m, ("BA", "A"), '.*';
    is-deeply B.new.+m, ("BA", "A"), '.+';
    is-deeply C.new.*m, ("CBA", "BA", "A"), 'each goes on behind its own class';
    is-deeply B.*m, ("BA", "A"), 'on a type object';
    is-deeply B.new.*n(1), ("B1A2", "A1"), 'callwith';
    is-deeply B.new.*s, ("B", "A"), 'every submethod';
    my class D is A { }
    is-deeply D.new.*s, ("A",), "a parent's submethod alone";
    is-deeply D.new.?s, Nil, 'which .? does not find';
    my class E { multi method m(Int $x) { "Ei" } }
    my class F is E { multi method m(Int $x) { "F" ~ callsame() } }
    is-deeply F.new.*m(1), ("FEi", "Ei"), 'multi methods';
}

subtest 'an object as a subscript is its .Int' => {
    plan 13;
    my class I { method Int { 2 } }
    my @a = 1..5;
    is @a[I.new], 3, 'read';
    is-deeply @a[I.new, 0], (3, 1), 'in a slice';
    @a[I.new] = 7;
    is-deeply @a, [1, 2, 7, 4, 5], 'assignment';
    @a[I.new]++;
    is @a[2], 8, '++';
    @a[I.new, 0] = 8, 9;
    is-deeply @a, [9, 2, 8, 4, 5], 'assignment to a slice';
    is @a[I.new]:exists, True, ':exists';
    is @a[I.new]:delete, 8, ':delete';
    is (1..5)[I.new], 3, 'of a Range';
    is Buf.new(1, 2, 3)[I.new], 3, 'of a Buf';
    my @b = [[1, 2, 3],];
    @b[0][I.new] = 9;
    is-deeply @b, [[1, 2, 9],], 'nested';
    my @c;
    @c[I.new].push(3);
    is @c.elems, 3, 'autovivification';
    my class P { method AT-POS($i) { $i.^name } }
    is P.new[I.new], 'Int', 'AT-POS of a class is handed the number';
    my class L does Iterable { method iterator { (0, 1).iterator } }
    is-deeply (5..9)[L.new], (5, 6), 'an Iterable object is a slice';
}

subtest 'other subscripts are unchanged' => {
    plan 3;
    my class I { method Int { 2 }; method Str { "k" } }
    my %h;
    %h{I.new} = 1;
    is-deeply %h, %(k => 1), 'an object as a hash key';
    my class N { }
    dies-ok { my @a = 1, 2; @a[N.new] }, 'an object without Int';
    my %o{Any};
    my $i = I.new;
    %o{$i} = 1;
    ok %o{$i}:exists, 'an object hash keeps the object';
}
