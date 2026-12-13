use Test;

# ADR-20766 / #21848: a routine declared in a block of the mainline is that
# block's `&name` lexical, also when it is not closed (it reads a block
# variable, holds `state`, is read as `&h`, is reached through `EVAL`, is
# wrapped). A unit-level routine called from inside the block keeps seeing
# the unit's routine. Every expected value below is rakudo's (2026.11).

plan 24;

sub h { "top" }
sub f { h() }

{
    my $x = "inner";
    my sub h { $x }
    is f(), "top", 'a block routine reading a block variable does not leak';
    is h(), "inner", 'the block calls it';
}

{
    my sub h { state $n = 0; ++$n }
    is f(), "top", 'a block routine with state does not leak';
    is h() ~ h(), "12", 'its state persists across calls';
}

for 1..2 {
    my sub h { state $n = 0; ++$n }
    is h(), 1, "each run of a loop body gets a fresh routine (run $_)";
}

{
    my sub h { "amp" }
    my $c = &h;
    is f(), "top", 'a block routine read as &h does not leak';
    is $c(), "amp", 'the code object is the block routine';
    is &h.name, "h", 'and carries its name';
}

{
    my sub h { "eval" }
    is f(), "top", 'a block that runs EVAL does not leak its routine';
    is EVAL('h()'), "eval", 'EVAL in the block sees the block routine';
}

{
    my $x = "sib";
    my sub h { $x }
    my sub k { h() }
    is f(), "top", 'a block routine calling a non-closed sibling does not leak';
    is k(), "sib", 'the sibling call reaches the block routine';
}

{
    my &r = do { my $x = "esc"; my sub h { $x }; sub r { h() }; &r };
    is r(), "esc", 'an escaped block routine calls the block routine of its activation';
    is f(), "top", 'and the unit routine is unchanged';
}

if True {
    my $x = "if";
    my sub h { $x }
    is f(), "top", 'an if body routine reading a variable does not leak';
}
is h(), "top", 'the if body routine is gone after the body';

{
    my sub h { "w" }
    &h.wrap(-> { "wrapped " ~ callsame });
    is h(), "wrapped w", 'a wrap inside the block wraps the block routine';
    is f(), "top", 'and leaves the unit routine alone';
}
is h(), "top", 'the wrapped block routine is gone after the block';

{
    my $base = 10;
    my sub h($n) { $n <= 0 ?? $base !! 1 + h($n - 1) }
    is h(3), 13, 'a non-closed block routine recurses into itself';
}

{
    my @c;
    for 1, 2 -> $v {
        my sub h { "v$v" }
        @c.push(&h);
    }
    is-deeply @c».(), ["v1", "v2"], 'each loop activation has its own routine';
}

{
    say h() if False;
    my $late = "late";
    my sub h { $late }
    is h(), "late", 'a routine reading a variable declared before it';
}

is h(), "top", 'the unit routine is unchanged after every block';
