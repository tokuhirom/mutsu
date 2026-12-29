use Test;

# A scalar that holds an array or a hash is written through like `@a` and `%h`.
# Every shape runs in a loop, so the warmed-up path answers as well.

sub thrice(&body) { my $r; $r = body() for ^3; $r }

{
    my $x = [1, 2, 3];
    my $same = $x;
    for ^5 -> $i { $x[1] = $i; $x[2] += 10; $x[0]++ }
    is-deeply $x, [6, 4, 53], 'store, += and ++ on a held array';
    is-deeply $same, $x, 'the other holder sees them';
    ok $same === $x, 'it is still the same array';
}
{
    my $h = { k => 1 };
    my $same = $h;
    for ^5 -> $i { $h<k> += 2; $h<n>++; $h{$i} = $i; $h<m> = $i }
    is $h<k>, 11, 'hash +=';
    is $h<n>, 5, 'hash ++ from an absent entry';
    is $h.elems, 8, 'hash stores';
    is $same<m>, 4, 'the other holder sees them';
}
{
    my $x = [1, 2];
    my @l = (^3).map({ $x[1]-- });
    is-deeply @l, [2, 1, 0], 'the postfix form answers the old value';
    is-deeply (++$x[0], --$x[0]), (2, 1).List, 'the prefix form answers the new one';
}

# The variable's own type, default and readonly say nothing about the element.
{
    my Array $x = [1, 2];
    $x[0] = 'a' for ^3;
    is $x[0], 'a', 'my Array $x';
    my $d is default(5) = [1, 2];
    $d[1] = 7 for ^3;
    is-deeply $d, [1, 7], 'is default';
    sub ro($p) { for ^3 { $p[0]++; $p[1] = 9 } }
    my @a = 1, 2;
    ro(@a);
    is-deeply @a, [4, 9], 'a readonly parameter';
    sub roh($p) { for ^3 { $p<a>++; $p<b> = 9 } }
    my %h = a => 1;
    roh(%h);
    is-deeply %h, %(a => 4, b => 9), 'a readonly parameter that holds a hash';
}

# The container's element type decides.
{
    my Int @a = 1, 2;
    my $x = @a;
    for ^3 { $x[0] = 5; $x[1]++ }
    is-deeply $x[0, 1], (5, 5), 'a typed array takes its type';
    throws-like { $x[0] = 's' }, X::TypeCheck::Assignment, 'and refuses another';
    is $x[0], 5, 'the refused store changed nothing';
    my Int %h = k => 1;
    my $h = %h;
    for ^3 { $h<k> += 1; $h<j> = 2 }
    is $h<k>, 4, 'a typed hash';
    throws-like { $h<k> = 's' }, X::TypeCheck::Assignment, 'and its refusal';
    my int8 @n = 1, 127;
    my $n = @n;
    $n[0]++ for ^3;
    is $n[0], 4, 'a native array';
    $n[1]++;
    is $n[1], -128, 'a native element wraps';
}
class Holder {
    has Int @.a is rw = 1, 2;
    has Str %.h is rw;
    has @.plain is rw = 0, 0;
    has %.ph is rw;
    has $.held is rw = [1, 2];
}
{
    my $o = Holder.new;
    my $x = $o.a;
    throws-like { $x[0] = 's' }, X::TypeCheck::Assignment, "a typed attribute's array through a variable";
    throws-like { $o.a[0] = 's' }, X::TypeCheck::Assignment, 'and through the accessor';
    my $h = $o.h;
    throws-like { $h<a> = 1 }, X::TypeCheck::Assignment, "a typed attribute's hash";
    throws-like { $o.h<a> = 1 }, X::TypeCheck::Assignment, 'and through the accessor';
    for ^4 { $o.a[1] += 2; $o.a[0]++; $o.plain[1] += 0.5; $o.ph<k> += 1; $o.ph<j>++; $o.held[0] += 3; $o.held[1]++ }
    is-deeply [$o.a.List], [5, 10], 'typed element updates through an accessor';
    is-deeply $o.plain, [0, 2.0], 'untyped ones';
    is-deeply $o.ph, %(j => 4, k => 4), 'hash ones';
    is-deeply $o.held, [13, 6], 'a scalar attribute';
}

# What is no plain array or hash keeps its own rule.
{
    my $l = (1, 2);
    throws-like { $l[0] = 3 }, X::Assignment::RO, 'a List';
    throws-like { $l[0]++ }, Exception, 'stepping an element of a List';
    my $m = Map.new('a', 1);
    dies-ok { $m<a> = 2 }, 'a Map';
    dies-ok { $m<a>++ }, 'stepping a Map';
    my $u;
    $u[2] = 1;
    is-deeply $u, [Any, Any, 1], 'an undefined scalar becomes an array';
    my $v;
    $v<a><b>++ for ^2;
    is-deeply $v, { a => { b => 2 } }, 'and a hash';
    my $s = [1 .. 3];
    $s[5] = 1;
    is $s.elems, 6, 'a gap';
    ok !($s[4]:exists), 'which is a hole';
    my $b = bag <a a b>;
    dies-ok { $b<a> = 1 }, 'a Bag';
    my $bh = <a a b>.BagHash;
    $bh<a>++; $bh<b> = 0;
    is-deeply $bh, <a a a>.BagHash, 'a BagHash';
    my $sh = array[int].new(1, 2);
    $sh[0] = 7;
    is $sh[0], 7, 'array[int]';
    throws-like { $sh[0] = 'x' }, Exception, 'which takes ints only';
    my $shaped = Array.new(:shape(2, 2));
    $shaped[1;1] = 4;
    is $shaped[1;1], 4, 'a shaped array';
}
class Doubler {
    has @.log;
    method AT-POS($i) { 10 * $i }
    method ASSIGN-POS($i, $v) { @!log.push("p$i=$v"); $v }
    method AT-KEY($k) { 1 }
    method ASSIGN-KEY($k, $v) { @!log.push("k$k=$v"); $v }
}
{
    my $d = Doubler.new;
    $d[1] = 2;
    $d<a> = 3;
    is-deeply $d.log, ['p1=2', 'ka=3'], 'a user container';
    my $r = [1, 2] but role { method AT-POS($i) { 42 } };
    is $r[0], 42, 'an array with a role';
}

# Element containers.
{
    my $x = [1, 2, 3];
    my $e := $x[1];
    $x[1] = 9;
    is $e, 9, 'a bound element sees the store';
    $x[1]++;
    is $e, 10, 'and the step';
    my $y = 5;
    $x[0] := $y;
    $x[0] = 6;
    is $y, 6, 'a store into a bound element reaches its variable';
    $x[0]++;
    is $y, 7, 'so does a step';
    my $h = { a => 1 };
    my $f := $h<a>;
    $h<a> = 2; $h<a>++; $h<a> += 1;
    is $f, 4, 'a bound hash entry';
    my $z := $x[2];
    my $w = [$x, $x];
    $w[0][2]++; $w[1][2] = $w[1][2] + 1;
    is $z, 5, 'through another array';
}

# Bindings, captures, closures and shadows.
{
    my @a = 1, 2;
    my $b := @a;
    for ^3 { $b[0]++; $b[1] += 2 }
    is-deeply @a, [4, 8], 'a scalar bound to an array';
    @a = 5, 6;
    is-deeply @a, [5, 6], 'the array assigned anew';
    $b[0] = 7;
    is-deeply @a, [7, 6], 'and a store after that';
    my $c = [0];
    my &inc = { $c[0]++ };
    inc() for ^3;
    $c[0] += 10;
    is $c[0], 13, 'a captured scalar';
    $c = [100];
    inc();
    is-deeply $c, [101], 'after it was given another array';
    { my $c = [1]; $c[0] = 2; is $c[0], 2, 'a shadow' }
    is $c[0], 101, 'does not touch the outer one';
    sub sl(\p) { p[0] = 'z'; p[1]++ }
    my @s = 1, 2;
    sl(@s);
    is-deeply @s, ['z', 3], 'a sigilless parameter';
    my $o = [1];
    $o[1] = $o;
    ok $o[1] === $o, 'an array stored into itself';
}
{
    my $x = [0, 0];
    my $h = {};
    await (^4).map: -> $t { start { for ^50 { my $l = [0]; $l[0]++; $l[0] += 1; die unless $l[0] == 2; $h{"$t"} = $_ } } };
    is-deeply $h, { '0' => 49, '1' => 49, '2' => 49, '3' => 49 }, 'stores from several threads';
}
{
    my $x = [1, 2];
    $x[0] = (1, 2);
    is-deeply $x[0], $(1, 2), 'a stored list is an item';
    is ($x[1] = 5), 5, 'the store answers the value';
    $x[0] = Nil;
    ok $x[0] === Any, 'Nil resets the element';
    is-deeply thrice({ my $q = [1, 2]; $q[1] = $q[0]; $q }), [1, 1], 'a fresh array each time';
}

# One call site whose result changes shape between runs.
{
    class Slot { has $.v is rw; has @.a; method c { @!a } }
    sub bump($o) { $o.v[1] += 1; $o.v[0]++; $o.v }
    is-deeply bump(Slot.new(v => [1, 1])), [2, 2], 'an array';
    is-deeply bump(Slot.new), [1, 1], 'an undefined attribute';
    is-deeply bump(Slot.new(v => [5, 5])), [6, 6], 'an array again';
    my int @n = 7, 7;
    is bump(Slot.new(v => @n)).join(' '), '8 8', 'a native array';
    is-deeply bump(Slot.new(v => [1])), [2, 1], 'a short array';
    dies-ok { bump(Slot.new(v => (1, 1))) }, 'a List';
    is-deeply bump(Slot.new(v => [0, 0])), [1, 1], 'and an array once more';

    sub last-of($o) { $o.a[*-1] += 1; $o.a[*-1]++; $o.a[0] += 1; $o.a }
    is-deeply last-of(Slot.new(a => [1, 2])), [2, 4], 'a computed index beside a plain one';
    is-deeply last-of(Slot.new(a => [3, 4, 5])), [4, 4, 7], 'on another object';
    is-deeply last-of(Slot.new(a => [1])), [4], 'and a third';

    my $s = Slot.new(a => [0, 0]);
    for ^4 { $s.c[1] += 2; $s.c[0]++ }
    is-deeply $s.a, [4, 8], 'a method that answers the array';
    my %h = k => 1;
    sub hash { %h }
    for ^3 { hash()<k> += 1; hash()<n>++ }
    is-deeply %h, %(k => 4, n => 3), 'a sub that answers a hash';
    my $c = { k => 1 };
    sub held is rw { $c }
    for ^3 { held()<k> += 1; held()<n>++ }
    is-deeply $c, { k => 4, n => 3 }, 'a sub that answers a scalar';

    class Tree { has @.kids; has @.count = 0, 0;
        method walk($d) { @!kids[0].walk($d + 1) if @!kids; self.count[0]++; self.count[1] += $d; $d } }
    my $t = Tree.new(kids => [Tree.new(kids => [Tree.new])]);
    $t.walk(1) for ^3;
    is-deeply $t.count, [3, 3], 'the outer frame of a recursion';
    is-deeply $t.kids[0].kids[0].count, [3, 9], 'and the inner one';
    $t.count[$t.count[0]++ - 3] += 10;
    is-deeply $t.count, [14, 3], 'a call result used in its own subscript';

    my $sum = Slot.new(a => [0 xx 4]);
    await (^4).map: -> $i { start { $sum.a[$i] += 1 for ^100 } };
    is-deeply $sum.a, [100 xx 4], 'from several threads';
    my @o = Slot.new(a => [1, 1]), Slot.new(a => [2, 2]);
    @o[$_ % 2].a[1] += 1 for ^6;
    is-deeply @o.map(*.a[1]).List, (4, 5), 'an accessor of an element';
}
# An accessor whose whole array is replaced between updates.
{
    my $o = Holder.new;
    for ^3 -> $i { $o.plain[0] += 1; $o.plain = [$i, $i]; $o.plain[1]++ }
    is-deeply $o.plain, [2, 3], 'a replaced attribute';
    my $keep := $o.plain;
    $o.plain[0] = 'x';
    is $keep[0], 'x', 'keeps its identity';
}

done-testing;
