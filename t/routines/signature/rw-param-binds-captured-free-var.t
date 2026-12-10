use Test;

# ADR-19693 stage 4: a closure that reads a captured outer scalar as an
# upvalue and hands it to an `is rw` / `is raw` / sigilless parameter binds
# the variable's shared cell. Every answer here is rakudo's.

plan 12;

sub increment($out is rw) { $out++ }
sub set-raw($out is raw, $v) { $out = $v }
sub set-sigilless(\out, $v) { out = $v }

{
    my $i = 0;
    my $thunk = { increment($i) };
    $thunk() for ^3;
    is $i, 3, 'an escaping closure increments the captured variable';
    my $peek = { $i };
    $thunk();
    is $peek(), 4, 'a second closure sees the shared cell';
}

{
    my $s = 'a';
    my &put = -> $v { set-raw($s, $v) };
    put('b');
    is $s, 'b', 'an `is raw` parameter writes the captured variable';
    my &put2 = -> $v { set-sigilless($s, $v) };
    put2('c');
    is $s, 'c', 'a sigilless parameter writes the captured variable';
}

{
    my $n = 10;
    my $bump = { increment($n); $n };
    is $bump(), 11, 'the closure reads its own write back';
    $n = 20;
    is $bump(), 21, 'and starts from the caller\'s later assignment';
}

{
    my $count = 0;
    my @c = (^3).map({ -> { increment($count) } });
    .() for @c;
    is $count, 3, 'closures made in a map share the one variable';
}

{
    my $hits = 0;
    my $t = { increment($hits); die "boom" };
    try $t();
    is $hits, 1, 'a write before die is kept';
}

{
    my Int $typed = 1;
    my $t = { set-raw($typed, "str") };
    throws-like { $t() }, X::TypeCheck::Assignment,
        'the captured variable keeps its type constraint';
    is $typed, 1, 'and a failed store leaves it unchanged';
}

{
    my $v = 1;
    sub get-name($x is rw) { $x.VAR.name }
    my $t = { get-name($v) };
    is $t(), '$v', 'the container is the captured variable';
}

{
    my $total = 0;
    await start { increment($total) } for ^4;
    is $total, 4, 'a start block writes the captured variable';
}
