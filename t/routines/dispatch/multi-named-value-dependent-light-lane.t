# A multi whose candidates read a value (`UInt:D`, `where`) and take named
# parameters: the same argument types may pick another candidate, or none, on
# the next call, whether the named argument is passed, renamed or omitted.
use Test;

plan 28;

multi a(UInt:D $n, :$k = 'dflt') { "uint $n $k" }
multi a(Int:D $n, :$k = 'other') { "int $n $k" }
{
    my @got;
    for ^20 -> $i {
        for $i, -1 - $i -> $n {
            @got.push: a($n);
            @got.push: a($n, k => $i);
        }
    }
    is @got.head(4).join('|'), 'uint 0 dflt|uint 0 0|int -1 other|int -1 0', 'first round';
    is @got.tail(4).join('|'), 'uint 19 dflt|uint 19 19|int -20 other|int -20 19', 'last round';
}

# The value is checked behind the name and behind a rename.
multi b(UInt:D :degree(:$d)!, UInt:D :index(:$i)!) { "deg $d idx $i" }
multi b(UInt:D $d, UInt:D $i, :$knots is copy = Whatever) {
    $knots = 'auto' if $knots ~~ Whatever;
    "pos $d $i $knots"
}
{
    my @got;
    for ^20 -> $n {
        @got.push: b(degree => $n, index => 1);
        @got.push: b(d => 1, i => $n);
        @got.push: b($n, 2);
        @got.push: b($n, 2, knots => 'given');
    }
    is @got.head(4).join('|'), 'deg 0 idx 1|deg 1 idx 0|pos 0 2 auto|pos 0 2 given', 'first round';
    is @got.tail(4).join('|'), 'deg 19 idx 1|deg 1 idx 19|pos 19 2 auto|pos 19 2 given', 'last round';
    dies-ok { b(degree => -1, index => 1) }, 'a negative named value matches no candidate';
    dies-ok { b(-1, 2) }, 'a negative positional matches no candidate';
    is b(degree => 3, index => 4), 'deg 3 idx 4', 'and the family still answers';
    dies-ok { b(degree => 3, index => 4, nope => 1) }, 'an unknown named argument is refused';
}

# `is copy` never reaches the caller, and starts fresh on every call.
{
    my $knots = 'mine';
    multi c(UInt:D $n, :$k is copy) { $k ~= $n; $k }
    multi c(Int:D $n, :$k is copy) { "neg" }
    my @got = (^10).map: { c($_, k => $knots) };
    is @got.join(','), (^10).map({ "mine$_" }).join(','), 'each call copies the argument';
    is $knots, 'mine', 'the caller keeps its value';
}

# A `where` runs once per call that reaches it.
{
    my $runs = 0;
    sub seen($v) { $runs++; $v > 5 }
    multi d(Int $n where { seen($n) }, :$k) { "big $n {$k // '-'}" }
    multi d(Int $n, :$k) { "small $n {$k // '-'}" }
    my @got = (^10).map: { d($_, k => $_) };
    is @got[5, 6].join('|'), 'small 5 5|big 6 6', 'the where picks per value';
    is d(7), 'big 7 -', 'and with the named argument omitted';
}
multi e(Int $n where * > 5, :$k) { "big $n {$k // '-'}" }
multi e(Int $n, :$k) { "small $n {$k // '-'}" }
{
    my @got;
    for ^10 -> $n { @got.push: e($n), e($n, k => $n) }
    is @got[10..13].join('|'), 'small 5 -|small 5 5|big 6 -|big 6 6', 'an inline where picks per value';
}

# A proto with named parameters checks its own value constraint per call.
proto p(UInt:D $n, $x, :$type, :$how) {*}
multi p(UInt:D $n, $x, Str:D :$type = 'T', :$how is copy = Whatever) {
    "$n $x $type {$how ~~ Whatever ?? 'w' !! $how}"
}
{
    my @got;
    for ^20 -> $n {
        @got.push: p($n, 'x');
        @got.push: p($n, 'x', type => 'U');
        @got.push: p($n, 'x', type => 'U', how => 'rec');
    }
    is @got.head(3).join('|'), '0 x T w|0 x U w|0 x U rec', 'through the proto, first round';
    is @got.tail(3).join('|'), '19 x T w|19 x U w|19 x U rec', 'last round';
    dies-ok { p(-1, 'x') }, 'the proto refuses a negative value';
    dies-ok { p(-1, 'x', type => 'U') }, 'also with a named argument';
    dies-ok { p(1, 'x', type => 5) }, 'the candidate refuses a wrong named type';
    dies-ok { p(1, 'x', nope => 5) }, 'the proto refuses an unknown name';
    is p(2, 'y', type => 'V'), '2 y V w', 'and the family still answers';
}
proto q(UInt:D $n, |) {*}
multi q(UInt:D $n, :$m is copy = 1) { "one $n $m" }
multi q(UInt:D $n, $x, :$m is copy = 2) { "two $n $x $m" }
{
    my @got;
    for ^10 -> $n { @got.push: q($n), q($n, 'x'), q($n, m => 5), q($n, 'x', m => 6) }
    is @got.tail(4).join('|'), 'one 9 1|two 9 x 2|one 9 5|two 9 x 6', 'a proto that ends in a capture';
    dies-ok { q(-1, m => 5) }, 'whose leading value is still checked';
}

# The dispatch frames are the same: nextsame, callsame, samewith.
multi r(UInt:D $n where * < 100, :$k) { $n > 3 ?? "top>" ~ callsame() !! "top $n $k" }
multi r(Int:D $n, :$k) { "rest $n $k" }
is (^6).map({ r($_, k => 'a') }).join('|'),
    'top 0 a|top 1 a|top 2 a|top 3 a|top>rest 4 a|top>rest 5 a', 'callsame reaches the next candidate';
multi s(UInt:D $n, :$acc = 1) { $n < 2 ?? $acc !! samewith($n - 1, acc => $acc * $n) }
multi s(Int:D $n, :$acc = 1) { 'neg' }
is s(10), 3628800, 'samewith passes the named argument on';
is s(-1), 'neg', 'the other candidate';

# A candidate declared later, in an inner scope, is seen.
{
    sub ask($n) { a($n, k => 'z') }
    is ask(4), 'uint 4 z', 'before';
    {
        multi a(UInt:D $n, :$k, :$in!) { "inner $n $k" }
        is a(4, k => 'z', :in), 'inner 4 z', 'an inner candidate wins in its scope';
    }
    is ask(4), 'uint 4 z', 'the outer answer stands after it';
}
