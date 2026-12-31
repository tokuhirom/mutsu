use Test;

# `cas` and the atomic operators on a scalar, which write its shared container
# without asking again what the declaration already says.
plan 88;

subset Even of Int where * %% 2;
class P { has $.n }
class Q is P { }

for 1, 2 -> $call {
    { my $v = 1; is-deeply (cas($v, 1, 5), $v), (1, 5), "untyped ($call)" }
    { my $v = 1; is-deeply (cas($v, 2, 5), $v), (1, 1), "another value ($call)" }
    { my Int $v = 1; is-deeply (cas($v, 1, 5), $v), (1, 5), "Int ($call)" }
    { my Even $v = 2; dies-ok { cas($v, 2, 5) }, "a subset refuses ($call)"; is $v, 2, "and is left alone ($call)" }
    { my Even $v = 2; is-deeply (cas($v, 2, 6), $v), (2, 6), "a subset takes ($call)" }
    { my UInt $v = 2; dies-ok { cas($v, 2, -6) }, "UInt refuses ($call)" }
    { my Str $v = 'a'; dies-ok { cas($v, 'a', 3) }, "Str refuses an Int ($call)" }
    { my $v = 5e0; is-deeply (cas($v, 5, 7), $v), (5e0, 5e0), "a Num is no Int ($call)" }
    { my $v; is-deeply (cas($v, Any, 7), $v), (Any, 7), "from Any ($call)" }
    { my $w = 3; my $v := $w; cas($v, 3, 4); is $w, 4, "a bound variable ($call)" }
    { my $v is default(7) = 3; cas($v, 3, 9); is $v, 9, "with a default ($call)" }

    { my atomicint $v = 1; { my atomicint $v = 9; $v⚛++; cas($v, 10, 20) }; $v⚛++; is $v, 2, "a hidden variable ($call)" }
    { my atomicint $v = 1; my &c = { $v⚛++; cas($v, 2, 8) }; c(); c(); is $v, 9, "a captured variable ($call)" }
    { my atomicint $v = 1; is-deeply (++⚛$v, $v⚛++, --⚛$v, $v⚛--, ⚛$v), (2, 2, 2, 2, 1), "steps ($call)" }
    { my atomicint $v = 5; $v ⚛= 7; $v ⚛+= 3; $v ⚛-= 1; is-deeply (atomic-fetch-add($v, 4), ⚛$v), (9, 13), "store and add ($call)" }
    { my atomicint $v = 9223372036854775807; $v⚛++; is $v, -9223372036854775808, "a step wraps around ($call)" }
    { my atomicint $v = 9223372036854775807; $v ⚛+= 2; is $v, -9223372036854775807, "an add wraps around ($call)" }
    { my $v = 9223372036854775807; cas($v, * + 2); is $v, 9223372036854775809, "cas with a block widens ($call)" }

    { my $v; my $p = P.new(n => 1); cas($v, Any, $p); ok $v === $p, "an object ($call)" }
    { my $p = P.new(n => 1); my $v = $p; cas($v, P.new(n => 1), Q.new); ok $v === $p, "another object with equal attributes ($call)" }
    { my $p = P.new(n => 1); my $v = $p; cas($v, $p, Q.new(n => 2)); is $v.n, 2, "the same object ($call)" }
    { my Q $v = Q.new; dies-ok { cas($v, $v, P.new) }, "a typed variable refuses another class ($call)" }
    { my $v = 5; atomic-assign($v, "x"); is atomic-fetch($v), "x", "an untyped store ($call)" }
    { my Int $v = 5; dies-ok { atomic-assign($v, "x") }, "a typed store refuses ($call)" }

    sub read-only($v) { cas($v, 3, 4) }
    dies-ok { read-only(3) }, "a read-only parameter ($call)";
    sub copied($v is copy) { cas($v, 3, 4); $v }
    is copied(3), 4, "a copied parameter ($call)";
    sub writable($v is rw) { cas($v, 3, 4) }
    { my $x = 3; writable($x); is $x, 4, "a writable parameter ($call)" }
    { my Even $x = 4; try writable($x); is $x, 4, "a writable parameter, another value ($call)" }
    { my @a = 3, 4; for @a -> $v is rw { cas($v, 3, 10) }; is @a.join(' '), '10 4', "a loop variable ($call)" }

    {
        my atomicint $v = 0;
        await (^4).map: { start { for ^300 { loop { my int $o = $v; last if cas($v, $o, $o + 1) == $o } } } };
        is $v, 1200, "cas from several threads ($call)";
    }
    {
        my atomicint $v = 0;
        await (^4).map: { start { $v⚛++ for ^300 } };
        is $v, 1200, "steps from several threads ($call)";
    }
    { my atomicint $v = 1; my $seen = $v; $v⚛++; is $seen, 1, "what was read stays ($call)" }

    # The value that is there, or the one that was seen, may be wrapped.
    { my @l = 5, 6; my $x; my &f = { $x }; $x := @l[0]; is-deeply (cas($x, 5, 10), $x, f()), (5, 10, 10), "bound to an element after a closure ($call)"; is @l.join(' '), '10 6', "and the element has it ($call)" }
    { my $h = 5; my $x = $h; cas($x, 5, 10); is $x, 10, "assigned from a variable ($call)" }
    { my Any $x = $(5); cas($x, 5, 10); is $x, 10, "assigned an item ($call)" }
    { my $x = 5; cas($x, $(5), 10); is $x, 10, "an item was seen ($call)" }
    { my $x = 5; my $y := $x; cas($x, $y, 11); cas($y, $x, 12); is $x, 12, "an alias was seen ($call)" }
    { my atomicint $x = 5; cas($x, 5.0, 9); is $x, 9, "a native one takes a Rat for its integer ($call)" }
    { my atomicint $x = 5; cas($x, <5>, 9); is $x, 9, "or an allomorph ($call)" }
    { my $h = 5e0; my $x = $h; cas($x, 5, 10); is-deeply $x, 5e0, "a Num from a variable is no Int ($call)" }
    { my $h = $(5); my class C { has $.v is rw; method t { cas($!v, 5, 9); $!v } }; is C.new(v => $h).t, 9, "an attribute ($call)" }
    {
        my @l = 5, 6; my $x; my &f = { $x }; $x := @l[0];
        await (^4).map: { start { for ^50 { loop { my $o = $x; last if cas($x, $o, $o + 1) === $o } } } };
        is $x, 205, "no store is lost through it ($call)";
    }
}
