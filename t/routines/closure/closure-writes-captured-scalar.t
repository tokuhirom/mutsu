use v6;
use Test;

# A small closure body that writes variables it captured. mutsu runs such a
# body without a call frame, and has to leave what it cannot compute there to
# the ordinary call before anything has changed (#14779, #17497).

plan 66;

# The value of the body, and the variable after it.
{
    my $n = 1;
    my &post = { $n++ };
    my &pre = { ++$n };
    my &down = { $n-- };
    is (post(), post(), $n), (1, 2, 3), '$n++ answers the old value';
    is (pre(), $n), (4, 4), '++$n answers the new value';
    is (down(), $n), (4, 3), '$n-- answers the old value';
}
{
    my $sum = 0;
    my &add = { $sum += $_ };
    add(1);
    add(2);
    is $sum, 3, '$sum += $_';
    add(2.5);
    is $sum, 5.5, 'a Rat operand';
    add(1e0);
    isa-ok $sum, Num, 'a Num operand';
    add('2');
    is $sum, 8.5, 'a Str operand';
    add(1) = 40;
    is $sum, 40, 'the value of an assignment is the variable';
    my $alias := add(2);
    $alias = 7;
    is $sum, 7, 'and can be bound';
}
{
    my $last = 0;
    my $hits = 0;
    my &max = { $last = $_ if $_ > $last; $hits++ };
    max($_) for 3, 1, 5, 2;
    is ($last, $hits), (5, 4), 'an assignment under a condition';
    my &odd = -> $x { $hits++ unless $x %% 2; $x };
    is (odd(3), odd(4), $hits), (3, 4, 5), 'a divisibility test';
    my &both = { $hits++; $last += $_; $hits > 6 };
    is (both(1), both(1), $hits, $last), (False, True, 7, 7), 'two variables, one read back';
    is-deeply (-> $x { $hits++ if $x > 9 })(1), Empty, 'a condition that does not hold';
}

# What plain arithmetic does not cover.
{
    my $big = 2 ** 62;
    my &double = { $big += $big };
    double();
    is $big, 2 ** 63, 'an Int grows out of a machine word';
    double();
    is $big, 2 ** 64, 'and goes on growing';
    my int $native = 9223372036854775807;
    my &step = { $native++ };
    step();
    is $native, -9223372036854775808, 'a native int wraps';
    my $undefined;
    my &count = { $undefined++ };
    count();
    count();
    is $undefined, 2, 'an undefined variable counts from 0';
    my $str = 'az';
    my &succ = { $str++ };
    succ();
    is $str, 'ba', 'a string increment';
    my $nan = 0;
    my &nan = { $nan++ if $_ == NaN; $nan++ if $_ != NaN };
    nan(NaN);
    nan(1e0);
    is $nan, 2, 'comparisons with NaN';
}

# Declared types and defaults.
{
    my Int $typed = 1;
    my &set = { $typed = $_ };
    throws-like { set('x') }, X::TypeCheck::Assignment, 'a typed variable refuses';
    is $typed, 1, 'and keeps its value';
    set(4);
    is $typed, 4, 'or takes the value';
    my $half = 0;
    my subset Even of Int where * %% 2;
    my Even $even = 2;
    my &more = { $half++; $even += $_ };
    throws-like { more(1) }, X::TypeCheck::Assignment, 'a subset refuses';
    is ($half, $even), (1, 2), 'after the statement before it ran once';
    my $default is default(9) = 1;
    my &reset = { $default = $_ };
    reset(Nil);
    is $default, 9, 'Nil restores the default';
}

# Which variable it is.
{
    my $n = 1;
    my &inc = { $n++ };
    sub readonly($n) { inc(); inc(); $n }
    is (readonly(50), $n), (50, 3), 'a read-only parameter of the caller is another variable';
    sub writable($n is rw) { inc(); $n }
    is (writable($n), $n), (4, 4), 'an `is rw` parameter is the same one';
    my $value := 5;
    my &bad = { $value++ };
    dies-ok { bad() }, 'a variable bound to a value refuses';
    my $param = -> $p { { $p++ }() };
    dies-ok { $param(3) }, 'and so does a read-only parameter';
    my $copy = -> $p is copy { my &f = { $p++ }; f(); f(); $p };
    is $copy(3), 5, 'a parameter that is a copy does not';
}
{
    sub counter { my $k = 0; my &up = { $k++ }; my &get = { $k }; &up, &get }
    my (&up1, &get1) := counter();
    my (&up2, &get2) := counter();
    up1();
    up1();
    up2();
    is (get1(), get2()), (2, 1), 'each call of a routine has its own variable';
    my $r = 1;
    my &up = { $r++ };
    up();
    my $other = 10;
    $r := $other;
    up();
    is ($r, $other), (11, 11), 'a variable bound after the closure was made';
    my @a = 5, 6;
    my $e = 1;
    my &add = { $e += 1 };
    $e := @a[1];
    add();
    is @a, (5, 7), 'or bound to an element';
    my $stored = 1;
    my $proxy := Proxy.new(FETCH => { $stored }, STORE => -> $, $v { $stored = $v * 2 });
    my &step = { $proxy++ };
    step();
    is $stored, 4, 'or to a Proxy';
}

# The argument is the variable the body writes.
{
    my $v = 1;
    my &set = { $v = 5; $_ + 1 };
    is set($v), 6, 'the topic shows what the body stored in it';
    my &count = { $v++; $_ };
    is count($v), 6, 'and what it counted';
    my &param = -> $x { $v = 9; $x };
    is (param($v), $v), (6, 9), 'a parameter does not';
}

# Loops and built-ins that call the block.
{
    my $sum = 0;
    my $n = 0;
    (1, 2, 3).map({ $sum += $_ }).eager;
    is $sum, 6, '.map over a List';
    my @a = 1, 2, 3;
    @a.map({ $sum += $_ }).eager;
    is $sum, 12, '.map over an Array';
    is @a.grep({ $n++; $_ > 1 }), (2, 3), '.grep';
    is $n, 3, '.grep calls it for each element';
    is @a.first({ $n++; $_ > 1 }), 2, '.first';
    is $n, 5, '.first stops';
    is (3, 1, 2).reduce({ $n++; $^a + $^b }), 6, '.reduce';
    is $n, 7, '.reduce calls it for each pair';
    $_++ for @a.map({ $n++; $_ });
    is @a, (2, 3, 4), 'the element itself is the value of $_';
    my @copy = @a.map({ $n++; $_ });
    @copy[0] = 99;
    is @a, (2, 3, 4), 'an array of the values is a copy';
}

# Around the call.
{
    my $n = 0;
    my &f = { $n++ };
    dies-ok { f(1, 2) }, 'surplus arguments';
    my &g = -> $x { $n++; $x };
    dies-ok { &g() }, 'missing arguments';
    is $n, 0, 'a call that does not bind runs nothing';
}
{
    my sub infix:<+>($a, $b) { 42 }
    my $q = 1;
    my &add = { $q = $q + 1 };
    add();
    is $q, 42, 'an operator the program declares';
}
{
    my $sunk = 0;
    my class Sinker { method sink { $sunk++ } }
    my $o = Sinker.new;
    my $n = 0;
    my &f = { $_; $n = 5; 1 };
    f($o);
    is $n, 5, 'an object as a statement';
    my $kept = 0;
    my &keep = { $kept = $_; 1 };
    keep($o);
    ok $kept === $o, 'an object assigned';
}
{
    my $n = 0;
    my &inc = { $n++ };
    my $lock = Lock.new;
    await (^4).map({ start { for ^50 { $lock.protect({ inc() }) } } });
    is $n, 200, 'from several threads, under a lock';
}
{
    my $self = 0;
    my &again = { $self++; $self < 5 ?? again() !! $self };
    is again(), 5, 'a block that calls itself';
    my $count = 0;
    EVAL '{ $count++ }() for ^3';
    is $count, 3, 'a block made by EVAL';
}

# Two names of one container.
{
    my $z = 0;
    sub g($q is rw) { my &f = { $z++; $q++ }; f(); f() }
    g($z);
    is $z, 4, 'a variable and an rw parameter bound to it';
}
{
    sub g($p is rw, $q is rw) { my &f = { $p++; $q++ }; f(); $p }
    my $z = 0;
    is g($z, $z), 2, 'two rw parameters bound to one variable';
    my ($a, $b) = 0, 0;
    is g($a, $b), 1, 'the same code with two variables';
    is g($z, $z), 4, 'and with one again';
}
{
    my $z = 1;
    sub g($q is rw) { (1, 2).map({ $z += $_; $q += $_ }).eager }
    g($z);
    is $z, 7, 'in .map';
}
{
    my @a = 1, 2;
    my $p := @a[0];
    my $q := @a[0];
    my &f = { $p++; $q++ };
    f();
    is @a, [3, 2], 'two variables bound to one element';
}
{
    my $z = 1;
    my $s = 0;
    sub g($q is rw) { my &f = { $q++; $s = $z; $s }; f() }
    is g($z), 2, 'the other name only reads';
    is $s, 2, 'and the value read is stored';
}
{
    my $z = 1;
    sub g(\q) { my &f = { $z = 5; q + 1 }; f() }
    is g($z), 6, 'a raw parameter';
    my $r := $z;
    my &f = { $z++; $r++; $z };
    is f(), 7, 'a variable bound to another';
}
