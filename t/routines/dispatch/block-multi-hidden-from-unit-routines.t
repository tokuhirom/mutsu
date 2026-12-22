use Test;

# A mainline block's `multi` candidate belongs to the block: a unit-level
# routine the block calls dispatches over the unit's candidates only, as its
# lexical outer says, while the block's own code sees both (#22076).

plan 13;

multi h(Int) { "top-int" }
multi h(Cool) { "top-cool" }
sub f { h(1) }
sub g(&c) { c() }

{
    my $x = "inner";
    multi h(Int $ where * > 0) { "inner $x" }
    is f(), 'top-int', 'a unit routine skips the block candidate';
    is h(1), 'inner inner', 'the block itself sees its candidate';
    is h("a"), 'top-cool', 'the block still sees the unit candidates';
    is g({ h(5) }), 'inner inner', 'a block closure passed to a unit routine keeps the block view';
    is f(), 'top-int', 'the unit view comes back on the next call';
    {
        multi h(Str) { "inner-str" }
        is h("s"), 'inner-str', 'a nested block sees its own candidate';
        is f(), 'top-int', 'a unit routine skips both blocks\' candidates';
    }
    is h("s"), 'top-cool', 'the nested block\'s candidate ends with it';
}

is h(1), 'top-int', 'after the block the unit sees its own candidates';
is f(), 'top-int', 'and so does a unit routine';

my @seen;
for 1..2 {
    multi h(Int $ where * > 5) { "loop" }
    @seen.push: f() ~ " " ~ h(9);
}
is-deeply @seen, ["top-int loop", "top-int loop"], 'a loop body\'s candidate is hidden on every pass';

{
    multi k(Int) { "only-inner" }
    sub kk { (try k(1)) // "none" }
    is k(1), 'only-inner', 'a block-only family still dispatches in the block';
    is kk(), 'only-inner', 'a routine declared in the block sees the block candidate';
}
