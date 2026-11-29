use Test;
use nqp;

# ADR-19613: a given/with body that reads `$_` only through the compiler keeps
# its topic in a frame slot. These pin that the slot path and the env path
# agree with rakudo on every shape the slot-closed scan admits, and on the
# shapes next to it that fall back to the env.

plan 24;

# The JSON::Fast `jsonify` shape: `with` on a sigilless parameter, type tests,
# method calls on the implicit topic, a nested `given` modifier, recursion.
{
    my @out;
    sub g(\obj) {
        with obj {
            if $_ ~~ Int { @out.push(.Str) }
            elsif nqp::istype($_, Rat) { @out.push(.contains(".") ?? $_ !! "$_.0") given .Str }
            elsif nqp::istype($_, Str) { @out.push(qq/"{.uc}"/); g(.chars) }
            else { die "Don't know how to jsonify {.^name}" }
        }
        else { @out.push('null') }
    }
    g(3); g(1.5); g("ab"); g(Any);
    is @out.join(","), '3,1.5,"AB",2,null', 'jsonify-shaped with/given body';
}

sub classify(\obj) {
    with obj {
        nqp::istype($_, Int) ?? "Int:" ~ .Str !! "other:" ~ .^name
    }
    else { "undef" }
}
is classify(42), 'Int:42', 'with on a value reads the topic';
is classify("x"), 'other:Str', '.^name on the topic';
is classify(Str), 'undef', 'without branch';

# Nested topicalizers each see their own topic, and the outer one is back
# after the inner one ends.
{
    my @seen;
    given 1 {
        @seen.push($_);
        given 2 { @seen.push($_); given 3 { @seen.push($_) } ; @seen.push($_) }
        @seen.push($_);
    }
    is @seen.join, '12321', 'nested given topics';
}

# The topic outside is untouched.
{
    $_ = 'outer';
    given 5 { my $x = $_ + 1 }
    is $_, 'outer', 'outer $_ is restored after a slot-closed given';
    with 7 { my $y = $_ * 2 }
    is $_, 'outer', 'and after a with';
}

# A for loop topic around a slot-closed given.
{
    my @r;
    for 1..3 { given $_ * 10 { @r.push($_ + 1) }; @r.push($_) }
    is @r.join(","), '11,1,21,2,31,3', 'for topic around a given';
}

# `given $x` aliases `$x`: a sub with an `is rw` parameter writes through.
{
    sub bump($v is rw) { $v++ }
    my $x = 1;
    given $x { bump($_) }
    is $x, 2, 'given $x passes the container to an is rw parameter';
    my $y = 10;
    with $y { bump($_); bump($_) }
    is $y, 12, 'with $y too';
    sub sbump(\v) { v = v + 5 }
    my $z = 1;
    given $z { sbump($_) }
    is $z, 6, 'a sigilless parameter writes through the topic';
}

# A read-only topic still refuses an is rw parameter.
{
    sub bump($v is rw) { $v++ }
    throws-like { given 42 { bump($_) } }, Exception, 'given 42 is read-only to is rw';
}

# Value forms.
{
    my $v = do given 3 { $_ * 2 };
    is $v, 6, 'do given value';
    my $w = ($_ ~ "!" given "hi");
    is $w, 'hi!', 'given statement modifier value';
    my @m = (.uc with "abc");
    is @m.join, 'ABC', 'with statement modifier';
    my $n = (.uc with Str);
    is $n.elems, 0, 'with modifier on an undefined topic is Empty';
}

# Fallbacks to the env path keep working.
{
    my @r;
    given 5 { when Int { @r.push("int $_") } }
    given "ab" { @r.push(.uc) if /a/ }
    given 3 { my $c = { $_ * 2 }; @r.push($c(4)) }
    given 3 { @r.push(EVAL '$_ + 1') }
    is @r.join(","), 'int 5,AB,8,4', 'when / regex / closure / EVAL bodies';
}

# A closure in the body sees the given's topic as its outer $_.
{
    my $f;
    given 9 { $f = -> { $_ } }
    is $f(), 9, 'a closure captures the given topic';
}

# A given inside a slot-closed given that is itself not slot-closed.
{
    my @r;
    given 1 { @r.push($_); given 2 { when 2 { @r.push($_) } }; @r.push($_) }
    is @r.join, '121', 'env-path given nested in a slot-closed one';
}

# DESTROY runs: the slot does not hold the topic past the block.
{
    my $destroyed = 0;
    class D { submethod DESTROY { $destroyed++ } }
    sub make { given D.new { my $s = .^name } }
    make() for ^50;
    $*VM.request-garbage-collection;
    make() for ^50;
    $*VM.request-garbage-collection;
    ok $destroyed > 0, 'topic objects are collected';
}

# Threads: each start block's given has its own topic.
{
    my @p = (^8).map: -> $i { start { given $i { $_ * 2 } } };
    is (await @p).join(","), '0,2,4,6,8,10,12,14', 'given in threads';
}

# `return` and `die` out of a slot-closed body.
{
    sub r($x) { given $x { return $_ + 1 } }
    is r(4), 5, 'return from a given body';
    sub d($x) { given $x { die "bad $_" } }
    throws-like { d(3) }, X::AdHoc, message => 'bad 3', 'die from a given body';
    $_ = 'kept';
    try { given 1 { die "x" } }
    is $_, 'kept', '$_ intact after a die out of a given';
}
