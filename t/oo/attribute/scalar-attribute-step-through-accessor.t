use Test;

# `$o.n += 1`, `$o.n++`, `my $r := $o.n`: the accessor of an `is rw` scalar
# attribute hands out the attribute's container on every call of a site, not
# only on the first.

plan 48;

class Plain { has $.n is rw = 0; method own { $!n } }
{
    my $o = Plain.new;
    for ^5 { $o.n += 2 }
    is $o.n, 10, '+= in a loop';
    is $o.own, 10, 'seen through $!n';
    my @post = (^3).map: { $o.n++ };
    is-deeply @post, [10, 11, 12], 'postfix ++ answers the old value';
    my @pre = (^3).map: { ++$o.n };
    is-deeply @pre, [14, 15, 16], 'prefix ++ answers the new value';
    my @down;
    @down.push($o.n--) for ^2;
    @down.push(--$o.n) for ^2;
    is-deeply @down, [16, 15, 13, 12], '-- both ways';
    for ^3 { $o.n ~= 'x' }
    is $o.n, '12xxx', '~= changes the type of an untyped attribute';
    for ^2 { $o.n = 1.5; $o.n++ }
    is $o.n, 2.5, '++ on a Rat';
}

# Several objects at one site.
{
    my @o = (^4).map: { Plain.new(n => $_ * 10) };
    for ^3 { for @o -> $o { $o.n += 1 } }
    is-deeply @o.map(*.n).List, (3, 13, 23, 33), 'each object has its own container';
    my $c = @o[1].clone;
    for ^2 { $c.n++ }
    is @o[1].n, 13, 'a clone does not step the original';
    is $c.n, 15, 'but itself';
}

# Undefined, big and overflowing values.
{
    class U { has $.n is rw }
    my @r = (^3).map: { my $o = U.new; $o.n++; $o.n++; $o.n };
    is-deeply @r, [2, 2, 2], '++ from undefined';
    my @p = (^2).map: { my $o = U.new; my $v = $o.n++; $v };
    is-deeply @p, [0, 0], 'and answers 0';
    my $o = Plain.new(n => 9223372036854775806);
    for ^3 { $o.n++ }
    is $o.n, 9223372036854775809, '++ past the machine integer';
    for ^3 { $o.n-- }
    is $o.n, 9223372036854775806, '-- back';
    $o.n = -9223372036854775807;
    for ^3 { $o.n-- }
    is $o.n, -9223372036854775810, '-- past the lowest one';
    $o.n = 'a9';
    for ^2 { $o.n++ }
    is $o.n, 'b1', '++ on a Str';
    $o.n = True;
    $o.n++;
    is $o.n, True, '++ on a Bool';
}

# Types, where clauses and defaults stay in force on later calls.
class Typed { has Int $.n is rw = 0; has $.w is rw where * < 5 = 0; has $.d is rw is default(42) }
{
    my $o = Typed.new;
    for ^3 { $o.n += 1 }
    is $o.n, 3, 'typed += in a loop';
    for ^2 { throws-like { $o.n ~= 'x' }, X::TypeCheck::Assignment, 'a Str is refused' }
    is $o.n, 3, 'the refused value is not stored';
    my @r;
    for ^7 { try { $o.w++ }; @r.push: $o.w }
    is-deeply @r, [1, 2, 3, 4, 4, 4, 4], 'where clause in force';
    for ^3 { $o.d++ }
    is $o.d, 45, 'is default: ++';
    for ^2 { my $r := $o.d; $r = 7; $r = Nil }
    is $o.d, 42, 'is default: Nil through the container';
    for ^2 { my $r := $o.n; $r = Nil }
    is-deeply $o.n, Int, 'typed: Nil through the container';
}

# Two classes at one site, and a subclass that redeclares the attribute.
{
    class A { has $.n is rw = 0 }
    class B { has Int $.n is rw = 0 }
    class C is A { has Str $.n is rw = '' }
    my @o = A.new, B.new, A.new, B.new;
    for ^3 { for @o -> $o { $o.n += 1 } }
    is-deeply @o.map(*.n).List, (3, 3, 3, 3), 'two classes at one site';
    for @o[1, 3, 1] -> $o { dies-ok { $o.n ~= 'z' }, 'the typed one refuses' }
    for @o[0, 2] -> $o { lives-ok { $o.n ~= 'z' }, 'the untyped one does not' }
    my $c = C.new;
    for ^2 { $c.n ~= 'q' }
    is $c.n, 'qq', 'the redeclared attribute';
    for ^2 { dies-ok { $c.n = 5 }, 'with its own type' }
}

# The bound container is the attribute's.
{
    my $o = Plain.new;
    my @c;
    for ^3 { my $r := $o.n; $r = $_; @c.push: $o.n }
    is-deeply @c, [0, 1, 2], 'a store through a bound name';
    my $r := $o.n;
    for ^3 { $o.n++ }
    is $r, 5, 'the bound name sees the steps';
    $o.n = 100;
    is $r, 100, 'and an assignment';
}

# An attribute bound to a variable or a Proxy.
{
    class Bound {
        has $.n is rw;
        method to(\c) { $!n := c; self }
    }
    my $x = 5;
    my $o = Bound.new.to($x);
    for ^3 { $o.n++ }
    is $x, 8, 'steps the variable it is bound to';
    my $log = '';
    my $p = 3;
    $o.to(Proxy.new(FETCH => -> $ { $p }, STORE => -> $, $v { $log ~= "s$v "; $p = $v }));
    for ^2 { $o.n += 1 }
    is $log, 's4 s5 ', 'a Proxy runs its STORE';
}

# An attribute that is not `is rw`, and a list in a scalar.
{
    class Ro { has $.n = 1 }
    my $o = Ro.new;
    for ^2 { dies-ok { $o.n++ }, 'not is rw: ++ refused' }
    for ^2 { dies-ok { $o.n += 1 }, 'not is rw: += refused' }
    is $o.n, 1, 'and unchanged';
    my $l = Plain.new(n => [1, 2]);
    for ^2 { $l.n[0]++ }
    is-deeply $l.n, [3, 2], 'an element of the array it holds';
    for ^2 { $l.n = 4; $l.n += 1 }
    is $l.n, 5, 'the array is replaced';
}

# A method written in the class, and one wrapped later.
{
    class M { has $!n = 0; method n is rw { $!n } }
    my $o = M.new;
    for ^3 { $o.n++ }
    is $o.n, 3, 'a method that returns the attribute';
    my $w = Plain.new;
    sub step { $w.n += 1 }
    step for ^2;
    Plain.^find_method('n').wrap(-> \s, | { callsame });
    step for ^2;
    is $w.own, 4, 'an accessor wrapped after two calls still steps';
}
