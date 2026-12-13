use Test;

# ADR-20766 (#20766): a routine declared in a block of the mainline is lexical
# to that block. A routine declared at the unit's top level resolves its free
# routine names in the unit's scope, so it never sees the block's routine,
# whatever block the mainline is executing when it is called. Every expected
# value below is rakudo's.

plan 24;

sub h { "top" }
sub f { h() }

{
    my sub h { "inner" }
    is f(), "top", 'a unit-level routine called from a bare block sees the unit routine';
    is h(), "inner", 'the bare block calls its own routine';
}

{
    sub h { "bare-sub" }
    is f(), "top", 'a bare `sub` in a block is lexical to it';
    is h(), "bare-sub", 'the block calls its own bare `sub`';
}

if True {
    my sub h { "if" }
    is f(), "top", 'an `if` body does not leak its routine to a unit-level routine';
    is h(), "if", 'the `if` body calls its own routine';
}
is h(), "top", 'the `if` body routine is gone after the body';

for 1 {
    my sub h { "for" }
    is f(), "top", 'a `for` body does not leak its routine';
    is h(), "for", 'the `for` body calls its own routine';
}

{
    my $i = 0;
    while $i++ < 1 {
        my sub h { "while" }
        is f(), "top", 'a `while` body does not leak its routine';
    }
}

with 42 {
    my sub h { "with" }
    is f(), "top", 'a `with` body does not leak its routine';
    is h(), "with", 'the `with` body calls its own routine';
}

given 7 {
    my sub h { "given" }
    is f(), "top", 'a `given` body does not leak its routine';
}
is h(), "top", 'the `given` body routine is gone after the body';

{
    my sub h { "r" }
    sub r { h() }
    is r(), "r", 'a routine declared in the block calls the block routine';
}

{
    my &escaped = do { my sub h { "esc" }; sub g { h() }; &g };
    is escaped(), "esc", 'an escaped routine of the block still calls the block routine';
}

{
    my @c;
    for 1, 2 -> $v {
        my sub h { "v$v" }
        @c.push(-> { h() });
    }
    is-deeply @c».(), ["v1", "v2"], 'a closure keeps the routine of the activation it was made in';
}

{
    my $x = 5;
    my sub h { $x * 2 }
    is h(), 10, 'the block routine reads a block lexical';
    $x = 6;
    is h(), 12, 'and sees its later value';
    is f(), "top", 'while a unit-level routine still sees the unit routine';
}

{
    my sub h($n) { $n <= 0 ?? 0 !! 1 + h($n - 1) }
    is h(5), 5, 'a block routine recurses into itself';
}

{
    my sub h(:$x = 3) { "named$x" }
    is h(:x(4)), "named4", 'a named-argument call reaches the block routine';
    is h(), "named3", 'and so does a call relying on the default';
}

is h(), "top", 'the unit routine is unchanged after every block';
