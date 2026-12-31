use Test;

# The keys of a `my enum` are lexical: what their names meant before the block
# shows again when the block ends (#25780).

plan 41;

sub yy { 8 }

sub after-for { for ^2 { my enum H (yy => 42); yy.Int }; yy.Int }
is after-for(), 8, 'a sub is back after a for loop of a routine';
is after-for(), 8, '... also in the second call';

sub after-while { my $n = 0; while $n++ < 2 { my enum H (yy => 42); yy.Int }; yy.Int }
is after-while(), 8, '... after a while loop';

sub after-loop { loop (my $i = 0; $i < 2; $i++) { my enum H (yy => 42); yy.Int }; yy.Int }
is after-loop(), 8, '... after a C-style loop';

sub after-last { for ^2 { my enum H (yy => 42); last }; yy.Int }
is after-last(), 8, '... after a loop that `last` left';

sub after-die { try { for ^2 { my enum H (yy => 42); die "x" } }; yy.Int }
is after-die(), 8, '... after a loop that an exception left';

my &closure = { for ^2 { my enum H (yy => 42); yy.Int }; yy.Int };
is closure(), 8, '... after a loop of a closure';

is (^2).map({ for ^2 { my enum H (yy => 42); yy.Int }; yy.Int }).join(' '), '8 8',
    '... after a loop of a map block';
is (^2).map({ { my enum H (yy => 42); yy.Int }(); yy.Int }).join(' '), '8 8',
    '... after a closure called in a map block';

sub nested {
    my @seen;
    for ^2 {
        for ^2 { my enum H (yy => 42); @seen.push: yy.Int }
        @seen.push: yy.Int;
    }
    @seen.join(' ')
}
is nested(), '42 42 8 42 42 8', 'a loop in a loop';

sub outer-key {
    my enum G (yy => 5);
    for ^2 { my enum H (yy => 42); yy.Int }
    yy.Int
}
is outer-key(), 5, 'the key of an enclosing enum of the routine is back';

{
    enum <xx zz>;
    if 1 { my enum H (zz => 42); is zz.Int, 42, 'a key hides one of a nameless enum' }
    is zz.Int, 1, '... which is back after the `if`';
    for ^1 { my enum <zz ww>; is zz.Int, 0, 'a nameless enum in a loop' }
    is zz.Int, 1, '... and the outer one after it';
    my $n = 0;
    while $n++ < 1 { my enum H (zz => 42); is zz.Int, 42, 'in a while loop' }
    is zz.Int, 1, '... and after it';
}

my @closures;
for ^2 { my enum H (yy => 42); @closures.push({ yy.Int }) }
is @closures.map({ $_() }).join(' '), '42 42', 'a closure of the loop keeps the key';

my $yy = 3;
sub scalar { for ^2 { my enum H (yy => 42); $yy++ }; $yy }
is scalar(), 5, 'a scalar of the same name is another symbol';

if 1 {
    my enum H (yy => 42);
    is EVAL('yy.Int'), 42, 'EVAL reads the key before a sub of its name';
    is EVAL('yy().Int'), 8, '... and calls the sub with parentheses';
    is EVAL('&yy()'), 8, '... or with the sigil';
}
is EVAL('yy.Int'), 8, 'EVAL reads the sub after the block';

sub gone { for ^2 { my enum H (vv => 42); vv.Int }; try { EVAL 'vv.Int' } // 'none' }
is gone(), 'none', 'a key that hid nothing is gone after the loop';

# A closure in the block of a `.map` or `.grep` reads the key before the enum
# that declares it, and a scope around has a key of the name, too.
{
    my enum G <gg kk>;
    is (1, 2).map({ my &c = { my $q = kk.Int; my enum H (kk => 42); $q }; c(1) }).join(','),
        '42,42', 'a closure in a .map block reads its own key ahead';
    is (1, 2).map({ my &c = sub { my $q = kk.Int; my enum H (kk => 42); $q }; c() }).join(','),
        '42,42', 'so does a sub';
    is (1, 2).map({ my &c = { my $q = { kk.Int }(); my enum H (kk => 42); $q }; c(1) }).join(','),
        '42,42', '... and a block in the closure';
    is (1, 2).map({ my &c = { my $q = kk.Int; my enum H (kk => 42); $q }; kk.Int ~ c(1) ~ kk.Int }).join(','),
        '1421,1421', 'the block around reads the outer key';
    is (1, 2).grep({ my &c = { my $q = kk.Int; my enum H (kk => 42); $q }; c(1) == 42 }).elems,
        2, 'the same in .grep';
}
{
    sub ss { 8 }
    is (1, 2).map({ my &c = { my $q = ss.Int; my enum H (ss => 42); $q ~ ss.Int }; c(1) }).join(','),
        '842,842', 'ahead of the enum a routine around is still called';
}
{
    my class tt { method Int { 7 } }
    is (1, 2).map({ my &c = sub { my $q = tt.Int; my enum H (tt => 42); $q }; c() }).join(','),
        '7,7', 'ahead of the enum a class around is still meant';
    is (1, 2).map({
        my &c = sub { my $s = tt.Int; my enum H (tt => 42); { $s += tt.Int; my enum I (tt => 43) }; $s };
        c()
    }).join(','), '50,50', '... also with a second enum in an inner block';
}

# A constant or a sigilless variable around the enum
{
    constant cc = 9;
    {
        is cc.Int, 42, 'ahead of the enum its key hides a constant around';
        my enum H (cc => 42);
        is cc.Int, 42, '... as it does after it';
    }
    is cc, 9, '... but not past the block';
    my &c = {
        my $q = cc.Int;
        my enum H (cc => 42);
        { $q ~= cc.Int; my enum I (cc => 43) }
        $q
    };
    is c(1), '4243', 'two enums in a closure';
    is (1, 2).map({
        my &c = { my $q = cc.Int; my enum H (cc => 42); { $q ~= cc.Int; my enum I (cc => 43) }; $q };
        c(1) ~ cc
    }).join(','), '42439,42439', '... in a .map block';
    my sub f { my $q = cc.Int; my enum H (cc => 42); $q }
    is f() ~ cc, '429', 'a sub';
}
{
    my \vv = 9;
    is (1, 2).map({ my &c = { my $q = vv.Int; my enum H (vv => 42); $q }; c(1) ~ vv }).join(','),
        '429,429', 'the same for a sigilless variable';
    { is vv.Int, 42, '... in a block'; my enum H (vv => 42) }
}
{
    my sub f(\pp) { my $q = pp; { $q ~= pp.Int; my enum H (pp => 42) }; $q }
    is f(5), '542', '... and for a sigilless parameter';
}
