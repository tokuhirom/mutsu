use Test;

# Atomic operations on attributes and array elements, with integers from
# literals and from other containers.

plan 53;

class Plain {
    has $.u = 5;
    has Int $.i = 5;
    has int $.n = 5;
    has atomicint $.a = 5;
    has Any $.w = 5;
    method cas-u($s, $v) { cas($!u, $s, $v) }
    method cas-i($s, $v) { cas($!i, $s, $v) }
    method cas-a($s, $v) { cas($!a, $s, $v) }
    method cas-w($s, $v) { cas($!w, $s, $v) }
    method post { $!a⚛++ }
    method pre { ++⚛$!a }
    method down { $!a⚛-- }
    method add($d) { $!a ⚛+= $d }
    method fetch-add($d) { atomic-fetch-add($!a, $d) }
    method read { ⚛$!a }
    method after { cas($!a, $!a, 40); $!a + 1 }
}

for ^2 {
    my $o = Plain.new;
    my $five = $o.u;
    is $o.cas-u($five, 6), 5, 'cas on an untyped attribute answers what was there';
    is $o.u, 6, 'and stores';
    is $o.cas-u(5, 9), 6, 'cas that sees another value answers it';
    is $o.u, 6, 'and stores nothing';
    is $o.cas-u(6, 'six'), 6, 'an untyped attribute takes a string';
    is $o.u, 'six', 'which it holds then';
    is $o.cas-u('six', 7), 'six', 'and an integer in its place';
    is $o.u, 7, 'which it holds then';

    is $o.cas-i(5, 6), 5, 'cas on an Int attribute';
    is $o.i, 6, 'stores';
    throws-like { $o.cas-i(6, 'x') }, X::TypeCheck, 'which takes no string';
    is $o.i, 6, 'and keeps its value';

    is $o.cas-a(5, 6), 5, 'cas on an atomicint attribute';
    is ($o.post, $o.pre, $o.down, $o.add(10), $o.fetch-add(5), $o.read), (6, 8, 8, 17, 17, 22),
        'the other atomic operations on it';
    is $o.after, 41, 'the method reads what its cas stored';
    is $o.a, 40, 'and so does everyone else';
}

# An attribute with a `where`, beside one without.
{
    class Bounded { has Int $.w where * < 10 = 5; has Int $.x = 5; method cw($n) { cas($!w, 5, $n) }; method cx($n) { cas($!x, 5, $n) } }
    my $o = Bounded.new;
    throws-like { $o.cw(20) }, X::TypeCheck, 'cas keeps to the where of an attribute';
    is $o.cw(7), 5, 'and stores what it allows';
    is ($o.cx(20), $o.x, $o.w), (5, 20, 7), 'the other attribute takes any integer';
}

# In blocks of a method, also on other threads.
{
    class Blocks {
        has atomicint $.a = 0;
        has Int $.i = 0;
        method threads($t, $n) { await start { for ^$n { loop { my int $o = $!a; last if cas($!a, $o, $o + 1) == $o } } } xx $t; $!a }
        method block { my &c = { $!a⚛++; cas($!i, 0, 7); $!i }; c() }
        method hand-out { -> { ++⚛$!a } }
        method typed { my &c = { cas($!i, $!i, 'x') }; c() }
        method both($other) { my &c = { $!a⚛++ }; $other.run(&c); $!a }
    }
    class Runner { has atomicint $.a = 50; method run(&c) { $!a⚛++; c(); $!a⚛++ } }
    my $o = Blocks.new;
    is $o.threads(4, 200), 800, 'cas in blocks of a method on four threads';
    is $o.block, 7, 'a block that a method calls';
    is $o.hand-out.(), 802, 'a block called after its method returned';
    my $r = Runner.new;
    is ($o.both($r), $r.a), (803, 52), "a block that another class's method calls";
    throws-like { $o.typed }, X::TypeCheck, 'an Int attribute takes no string there';
    is ($o.a, $o.i), (803, 7), 'and all of it is seen outside';
}

# A parent's private attribute with the name of the child's.
{
    class Base { has $!v = 1; method up { cas($!v, 1, 2); cas($!v, 2, 3) }; method base { $!v } }
    class Child is Base { has $!v = 1; method mine { cas($!v, 1, 9) }; method child { $!v } }
    my $c = Child.new;
    is $c.up, 2, 'cas in a method of the parent';
    is $c.mine, 1, 'and in one of the child';
    is ($c.base, $c.child), (3, 9), 'each works on its own attribute';
}

# Elements.
{
    my $h = 5;
    my @u = $h, 5;
    my Int @i = 5, 5;
    my atomicint @a = 5, 5;
    for ^2 -> $k {
        my $seen = @u[$k];
        cas(@u[$k], $seen, 6);
        cas(@u[$k], 6, 7);
        cas(@i[$k], 5, 6);
        cas(@i[$k], 6, 7);
        cas(@a[$k], 5, 6);
        cas(@a[$k], 6, 7);
        cas(@a[$k], 1, 100);
    }
    is-deeply [@u.map(*.Int)], [7, 7], 'cas on elements of an untyped array';
    is-deeply [@i.map(*.Int)], [7, 7], 'of an Int array';
    is-deeply [@a.map(*.Int)], [7, 7], 'and of an atomicint array';
    throws-like { cas(@i[0], 7, 'x') }, X::TypeCheck, 'a typed element takes no string';
    cas(@u[0], 7, 'x');
    is @u[0], 'x', 'an untyped one does';
    is cas(@u[0], 'x', 8), 'x', 'and an integer after it';
    is @u[0], 8, 'which it holds then';
}

# Threads.
{
    class Count { has atomicint $.v = 0; method add($n) { for 1..$n -> int $i { loop { my int $o = $!v; last if cas($!v, $o, $o + $i) == $o } } } }
    my $c = Count.new;
    await start { $c.add(500) } xx 4;
    is $c.v, 4 * [+](1..500), 'threads that compete for an attribute';
    my atomicint @v = 0;
    await start { for 1..500 -> int $i { loop { my int $o = @v[0]; last if cas(@v[0], $o, $o + $i) == $o } } } xx 4;
    is @v[0], 4 * [+](1..500), 'and for an element';
}
