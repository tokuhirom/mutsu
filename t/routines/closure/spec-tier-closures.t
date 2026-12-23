# Closures in the specializing tier (ADR-23196 C2). The tier never runs in a
# program with `use Test`, so this file reports for itself.
my $n = 0;
my $offset = 7;
my $failed = 0;
sub is($got, $expected, $what) {
    $n = $n + 1;
    if $got eqv $expected { say "ok $n - $what" }
    else { $failed = $failed + 1; say "not ok $n - $what\n# got {$got.raku}, expected {$expected.raku}" }
}
sub warm(&f, $a = 1, $times = 400) { my $r; for ^$times { $r = f($a) }; $r }

say "1..46";

# A captured variable, never written and written.
{
    sub adder($k) { my $fixed = $k; -> $a { my $c = $a + $fixed; $c > 10 ?? $c - 1 !! $c * 2 } }
    my $one = adder(1);
    my $five = adder(5);
    is warm($one, 3), 8, 'a never-reassigned capture';
    is $five(3), 16, 'another closure of the same code reads its own capture';
    is $five(30), 34, 'the other branch';
    is $one(30), 30, 'and the first closure still reads its own';
}
{
    sub counted() { my $k = 1; my $f = -> $a { my $c = $a * 2; $c + $k }; ($f, -> $v { $k = $v }) }
    my ($f, $set) = counted();
    is warm($f, 3), 7, 'a reassigned capture';
    $set(100);
    is $f(3), 106, 'the closure sees the new value';
    $set(0.5);
    is $f(3), 6.5, 'a capture of another type';
    $set("7");
    is $f(3), 13, 'a capture holding a string';
}

# Arguments of other kinds after the tier has settled.
{
    sub mk() { my $b = 7; -> $a { my $c = $a + $b; $c > 10 ?? $c - $b !! $c * 2 } }
    my $f = mk();
    is warm($f, 1), 16, 'Int arguments';
    is $f(1.5), 17.0, 'a Rat argument';
    is $f(1e0), 16e0, 'a Num argument';
    is $f("4"), 4, 'a Str argument';
    is $f(2 ** 70), 2 ** 70, 'a big Int argument';
    is $f(1), 16, 'an Int argument again';
}

# Overflow in the middle of the body.
{
    sub mk() { my $k = 3; -> $a { my $c = $a * $a; my $d = $c + $k; $d - $c } }
    my $f = mk();
    is warm($f, 5), 3, 'a product that fits';
    is $f(2 ** 40), 3, 'a product that does not';
}

# An exception leaves the closure usable.
{
    sub mk() { my $k = 12; -> $a { my $c = $k div $a; $c + 1 } }
    my $f = mk();
    is warm($f, 4), 4, 'a division';
    my $died = False;
    { my $r = $f(0); $r.Str; CATCH { default { $died = True } } }
    is $died, True, 'a division by zero dies';
    is $f(3), 5, 'the next call runs';
}

# A caller's variable of the captured name stays out of the closure.
{
    sub mk() { my $x = 10; -> $a { my $c = $a + $x; $c * 2 } }
    my $f = mk();
    sub shadow($g) { my $x = 1000; my $r = $g(1); $r + $x }
    my $r; for ^400 { $r = shadow($f) }
    is $r, 1022, "the capture, not the caller's variable of the same name";
}

# `.map` and `.grep` blocks run through the same body, element by element.
{
    sub mapped(@l, $b) { @l.map(-> $a { my $c = $a + $b; $c > 10 ?? $c - $b !! $c * 2 }).List }
    is mapped((^400).List, 7).sum, 79862, 'a .map block over a list';
    is mapped((1, 2.5, "3", 1e1, 2 ** 70), 7), (16, 19.0, 20, 10e0, 2 ** 70), 'elements of other kinds';
    my @a = ^400;
    is @a.map(-> $a { my $c = $a * 2; $c + 1 }).sum, 160000, 'over an array';
    is @a.grep(-> $a { my $c = $a % 7; $c == 3 }).elems, 57, 'a .grep block';
    is @a.map(-> $a, $q { my $c = $a + $q; $c * 2 }).sum, 159600, 'two elements a call';
    is @a.grep(-> $a, $q { $a + $q > 790 }).elems, 2, '.grep of two elements a call';
    is @a.map({ $^x * 2 + $^x }).sum, 239400, 'a placeholder block';
    is @a.map(-> $a { my $c = $a + $offset; $c - 1 }).sum, 82200, 'a file-scope capture';
    is @a.sum, 79800, 'the array is unchanged';
}
{
    # An array element stays one element, and binds without its container.
    my @rows = [1, 2], [3, 4];
    is @rows.map(-> $r { $r }).map(*.elems).List, (2, 2), 'array elements through a .map';
    is (1, [2, 3], 4).map(-> $r { $r }).raku, '(1, $[2, 3], 4).Seq', 'a mixed list';
    is (1, Any, 3).map(-> $r { $r.defined ?? 1 !! 0 }).List, (1, 0, 1), 'an undefined element';
}
{
    # A control exception from code the block calls.
    my $skip = { next if $_ == 3; last if $_ == 6; $_ };
    is (1..10).map(-> $a { $skip($a) }).List, (1, 2, 4, 5), 'next and last below a .map block';
    is (1..10).grep(-> $a { $skip($a) }).List, (1, 2, 4, 5), 'next and last below a .grep block';
}
{
    # The block dies: the elements before it are kept out, the loop is left.
    my $k = 12;
    my $died = False;
    { my @r = (4, 3, 0, 2).map(-> $a { my $c = $k div $a; $c + 1 }); CATCH { default { $died = True } } }
    is $died, True, 'a dying .map block';
    is (4, 3, 2).map(-> $a { my $c = $k div $a; $c + 1 }).List, (4, 5, 7), 'and the next .map runs';
}
{
    my $total = 0;
    (^400).map(-> $a { my $c = $a + 1; $total += $c; $c }).sink;
    is $total, 80200, 'a block that writes a captured variable';
}

# A closure called with its own result, and one that calls another.
{
    sub mk() { my $k = 2; my $in = -> $a { my $c = $a + $k; $c * $k }; -> $a { my $r = $in($a); $r + 1 } }
    my $f = mk();
    is warm($f, 3), 11, 'a closure calling a captured closure';
    is $f("3"), 11, 'the same with a string';
}

# A user's operator declared later applies.
class Money { has $.v }
{
    sub mk() { my $k = 2; -> $a { my $c = $a + $k; $c + 1 } }
    my $f = mk();
    is warm($f, 3), 6, 'before';
    is EVAL('multi infix:<+>(Money $a, Int $b) { $a.v + $b }; Money.new(v => 40) + 2'), 42, 'an EVAL adds an operator';
    is $f(3), 6, 'plain numbers after it';
}

# Another thread runs the same closure.
{
    sub mk() { my $k = 9; -> $a { my $c = $a + $k; $c > 10 ?? $c - $k !! $c * 2 } }
    my $f = mk();
    is warm($f, 5), 5, 'on the first thread';
    is await(start { my $r; for ^400 { $r = $f(1) }; $r }), 20, 'on another thread';
    is $f(1), 20, 'and back';
}

# A wrapped callee inside a closure. `.wrap` ends the tier for the process.
{
    sub callee($a) { $a + 1 }
    my $f = -> $a { my $c = callee($a); $c * 2 };
    warm($f, 3);
    &callee.wrap(-> $a { callsame() + 100 });
    is $f(3), 208, 'a wrapper installed after the closure settled';
}
exit $failed ?? 1 !! 0;
