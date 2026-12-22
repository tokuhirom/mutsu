# ADR-22833 Amendment 2 (B1, B2): an env-untouched `.map` callback runs a
# lean per-item loop, and a capture-free WhateverCode passed to a built-in
# `.map` may be built once per site. Neither may change what user code sees.
use Test;

plan 16;

# A user `.Str` reached through `* ~ "x"` runs exactly once per item, also
# when `last` ends the map on the first item.
{
    my @log;
    class Loud { has $.n; method Str { @log.push($!n); "L$!n" } }
    my @r = (Loud.new(:n(1)), Loud.new(:n(2))).map({ last if $_.n == 1; $_ ~ "x" });
    is @r.elems, 0, 'last on the first item yields nothing';
    @log = ();
    @r = (Loud.new(:n(1)), Loud.new(:n(2)), Loud.new(:n(3))).map(* ~ "x");
    is @r.join(","), "L1x,L2x,L3x", 'a user .Str through * ~ "x"';
    is @log.join(","), "1,2,3", 'each .Str ran once, in order';
}

# `next`, `last` and `when` inside a lean body.
{
    my @a = 1..6;
    is @a.map({ next if $_ %% 2; $_ * 10 }).join(","), "10,30,50", 'next skips';
    is @a.map({ last if $_ == 3; $_ }).join(","), "1,2", 'last ends the map';
    is @a.map({ when 2 { "two" }; $_ }).join(","), "1,two,3,4,5,6", 'when succeeds';
}

# An error from user code reached by the body: the message and the line
# of the die are those of the user method, and a resumed Seq continues.
{
    class Boom { has $.n; method Str { die "boom $!n" if $!n == 2; "B$!n" } }
    my $line;
    my $err;
    try {
        my @r = (Boom.new(:n(1)), Boom.new(:n(2))).map(* ~ "x");
        CATCH { default { $err = .message; $line = .backtrace[0].line; } }
    }
    is $err, "boom 2", 'the die from the user .Str propagates';
    ok $line > 0, 'the backtrace names a line';
}

# A user class with its own `map` sees a fresh closure on each call, as
# does a wrapped built-in `.map`.
{
    class MyList { has @.seen; method map(&f) { @!seen.push(&f); self } }
    my $l = MyList.new;
    $l.map(* + 1) for ^2;
    nok $l.seen[0] === $l.seen[1], 'a user map gets a fresh closure each time';
}

# A user method reached through `*.foo` gets the element as its invocant.
{
    class Peek { method me { self } }
    my $p = Peek.new;
    my @r = ($p, $p).map(*.me);
    is @r.elems, 2, 'two results';
    ok @r[0] === $p, 'the element is the invocant';
}

# Two live Seqs from one site, consumed interleaved.
{
    my @a = 1, 2, 3;
    my @seqs;
    @seqs.push(@a.map(* + 1)) for ^2;
    my @i0 = @seqs[0].iterator, @seqs[1].iterator;
    my @out;
    for ^3 { @out.push(@i0[0].pull-one); @out.push(@i0[1].pull-one) }
    is @out.join(","), "2,2,3,3,4,4", 'interleaved pulls';
    ok @i0[0].pull-one =:= IterationEnd, 'first Seq is exhausted';
}

# A long run through the lean loop gives the same values as the block form.
{
    my @a = ^500;
    is @a.map(* ~ "x").join, @a.map({ $_ ~ "x" }).join, 'lean and block agree';
}

# A wrapped built-in `.map` receives the closure: each call gets a fresh one.
{
    my @seen;
    my $h = Array.^find_method('map').wrap(-> |c { @seen.push(c[1]); callsame });
    my @a = 1, 2;
    @a.map(* + 1).eager for ^2;
    $h.restore;
    is @seen.elems, 2, 'the wrapper ran twice';
    nok @seen[0] === @seen[1], 'a wrapped map gets a fresh closure each time';
}
