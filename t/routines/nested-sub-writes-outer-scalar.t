use Test;

# #23855: a sub declared inside a routine writes the variables of that routine.

plan 28;

# Plain store and increment, repeated calls of the enclosing routine.
{
    sub counter($by) {
        my $n = 0;
        my $last;
        my sub add($v) { $n = $n + $v; $last = $v; $n++; }
        add($_) for 1 .. $by;
        ($n, $last)
    }
    is-deeply counter(3), (9, 3), 'a nested sub stores to and increments outer scalars';
    is-deeply counter(1), (2, 1), 'the next call starts from its own variables';
    is-deeply counter(0), (0, Any), 'and a call that runs no store sees none';
}

# In a method, next to attribute writes.
{
    class Rows {
        has $.done = 0;
        method collect(@in) {
            my Int $rows = 0;
            my Str $field = '';
            my @out;
            my sub keep() { @out.push($field); $field = ''; $!done++; }
            my sub add(Str $s) { $field ~= $s; $rows++; }
            for @in { $_ eq ',' ?? keep() !! add($_) }
            keep();
            (@out.List, $rows)
        }
    }
    my $r = Rows.new;
    is-deeply $r.collect(<a b , c>), (('ab', 'c'), 3), 'two sibling subs share the scalars';
    is $r.done, 2, 'attribute writes beside them';
}

# Typed variables keep their checks.
{
    sub typed($v) {
        my Int $x = 5;
        my sub set() { $x = $v; $x }
        set();
        $x
    }
    is typed(7), 7, 'a typed outer scalar takes a matching value';
    throws-like { typed('no') }, X::TypeCheck::Assignment, 'and refuses another';

    sub reset-typed() {
        my Int $x = 5;
        my sub clear() { $x = Nil }
        clear();
        $x
    }
    is-deeply reset-typed(), Int, 'Nil resets it to its type object';

    sub defaulted() {
        my $x is default(42) = 1;
        my sub clear() { $x = Nil }
        clear();
        $x
    }
    is defaulted(), 42, 'and an `is default` one to its default';
}

# Values that are not plain scalars.
{
    sub list-in-scalar() {
        my $x;
        my sub set() { $x = (1, 2, 3) }
        set();
        my @a = $x;
        (+@a, $x.elems)
    }
    is-deeply list-in-scalar(), (1, 3), 'a list stored in an outer scalar is one item';

    sub array-in-scalar() {
        my $x;
        my @src = 1, 2;
        my sub set() { $x = @src }
        set();
        @src.push(3);
        $x.elems
    }
    is array-in-scalar(), 3, 'an array stored in it is shared, not copied';

    sub copies() {
        my $x = 1;
        my $y;
        my sub set() { $y = $x }
        set();
        $x = 2;
        $y
    }
    is copies(), 1, 'one scalar stored in another is copied';
}

# The store and the increment as expressions.
{
    sub as-value() {
        my $x = 1;
        my @seen;
        my sub f() { @seen.push($x++); @seen.push(++$x); @seen.push(($x = 10)); @seen.push($x--); @seen.push(--$x) }
        f();
        (|@seen, $x)
    }
    is-deeply as-value(), (1, 3, 10, 10, 8, 8), 'the value of each form';

    sub undefined() {
        my $x;
        my sub f() { $x++ }
        my $first = f();
        ($first, $x)
    }
    is-deeply undefined(), (0, 1), '++ on an undefined scalar';

    sub strings() {
        my $x = 'az';
        my sub f() { $x++; $x }
        f()
    }
    is strings(), 'ba', '++ on a string';
}

# Read-only and rebound variables.
{
    sub param($p) { my sub f() { $p = 2 }; f(); $p }
    dies-ok { param(1) }, 'a read-only parameter refuses a store from a nested sub';
    sub param-inc($p) { my sub f() { $p++ }; f(); $p }
    dies-ok { param-inc(1) }, 'and an increment';
    sub param-copy($p is copy) { my sub f() { $p = $p + 1; $p++ }; f(); $p }
    is param-copy(1), 3, 'an `is copy` parameter takes both';
    sub param-rw($p is rw) { my sub f() { $p = 9; $p++ }; f() }
    my $mine = 1;
    param-rw($mine);
    is $mine, 10, 'an `is rw` parameter writes the caller\'s variable';

    sub bound-value() {
        my $a = 1;
        my sub set() { $a = 5 }
        $a := 3;
        set();
        $a
    }
    dies-ok { bound-value() }, 'one bound to a value refuses the store';
}

# Recursion and escape.
{
    sub depth($n) {
        my $here = $n;
        my sub bump() { $here = $here + 100; $here++ }
        depth($n - 1) if $n;
        bump();
        $here
    }
    is depth(3), 104, 'each activation writes its own variable';

    sub self-recursive() {
        my $calls = 0;
        my sub walk($n) { $calls++; walk($n - 1) if $n; }
        walk(4);
        $calls
    }
    is self-recursive(), 5, 'a recursive nested sub shares one variable';

    sub make() { my $n = 0; my sub next-one() { $n = $n + 1; $n++; $n }; &next-one }
    my &a = make();
    my &b = make();
    a(); a();
    is-deeply (a(), b()), (6, 2), 'an escaped nested sub keeps the variable of its call';

    sub two-levels() {
        my $x = 0;
        my sub outer() { my sub inner() { $x = $x + 1; $x++ }; inner(); inner(); }
        outer();
        $x
    }
    is two-levels(), 4, 'through two levels of nesting';
}

# Other holders of the variable.
{
    sub shared-with-block() {
        my $x = 0;
        my &read = { $x };
        my sub set() { $x = 5; $x++ }
        set();
        read()
    }
    is shared-with-block(), 6, 'a block that captured the variable sees the writes';

    sub from-thread() {
        my $x = 0;
        my sub set() { $x = $x + 1; $x++ }
        await start { set() };
        set();
        $x
    }
    is from-thread(), 4, 'a write from another thread is seen';

    sub shadowed() {
        my $x = 1;
        my sub set() { my $x = 7; $x = 8; $x++; $x }
        (set(), $x)
    }
    is-deeply shadowed(), (9, 1), 'the nested sub\'s own variable is not the outer one';

    sub proxied() {
        my $log = '';
        my $x := Proxy.new(FETCH => method () { 1 }, STORE => method ($v) { $log ~= "[$v]" });
        my sub set() { $x = 4; $x++ }
        set();
        $log
    }
    is proxied(), '[4][2]', 'a Proxy runs its STORE';
}
