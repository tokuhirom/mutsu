use Test;

# ADR-19693 stage 4: a bare block's local is mirrored into the env, and an
# `is rw` / `is raw` / sigilless parameter given it binds the variable's own
# container. Every answer here is rakudo's.

plan 23;

{
    my $v = 1;
    my $peek = { $v };
    my $mk = -> $x is raw { $x = 10; $peek() };
    is $mk($v), 10, 'a caller closure sees the write during the call';
    is $v, 10, 'the raw parameter wrote the bare-block local';
}

{
    my $v = 1;
    sub inc-die($x is rw) { $x = 5; die "boom" }
    try inc-die($v);
    is $v, 5, 'a write before die is kept';
}

{
    my $v = 1;
    my $mk = -> \x { x = 7 };
    $mk($v);
    is $v, 7, 'a sigilless parameter writes the bare-block local';
    my $c = { $v };
    is $c(), 7, 'a closure made afterwards sees the new value';
    $v = 8;
    is $c(), 8, 'and a later plain assignment';
}

{
    my $v = 1;
    sub bump($x is rw) { $x++ }
    bump($v) for ^3;
    is $v, 4, 'repeated rw calls accumulate';
    $v = 20;
    bump($v);
    is $v, 21, 'an assignment between calls is seen by the next call';
}

{
    my $v = 1;
    sub twice($x is rw) { $x *= 2 }
    {
        twice($v);
        is $v, 2, 'a nested bare block passes the outer local';
    }
    is $v, 2, 'the outer block sees it after the nested block';
}

{
    my Int $v = 1;
    sub set-str($x is rw) { $x = "s" }
    throws-like { set-str($v) }, X::TypeCheck::Assignment,
        'the local keeps its type constraint';
    is $v, 1, 'and a failed store leaves it unchanged';
}

{
    my $v = 1;
    sub get-var($x is rw) { $x.VAR.name }
    is get-var($v), '$v', 'the container is the caller variable';
}

{
    my $v = 3;
    my @seen;
    sub add-one($x is rw) { $x += 1 }
    for ^2 { add-one($v); @seen.push: $v }
    is @seen.join(','), '4,5', 'a loop body in the block passes the local';
}

# A pointy block called on a bare-block local it does not capture.
{
    my $v = 1;
    my $mk = -> $x is raw { $x = 3 };
    $mk($v);
    is $v, 3, 'an `is raw` pointy parameter writes the local';
    my $c = { $v };
    $mk($v) for ^2;
    is $c(), 3, 'a closure made between calls reads the same container';
    $v = 4;
    is $c(), 4, 'and sees a later plain assignment';
}

{
    my $v = 1;
    my $mk = -> $x is rw { $x++ };
    $mk($v) for ^3;
    is $v, 4, 'an `is rw` pointy parameter accumulates';
    {
        $mk($v);
        is $v, 5, 'called from a nested block on the outer local';
    }
    is $v, 5, 'the outer block keeps it after the nested block';
}

{
    my $v = 1;
    my $mk = -> \x { x = 7; die "boom" };
    try $mk($v);
    is $v, 7, 'a sigilless pointy parameter keeps a write before die';
}

{
    my Int $v = 1;
    my $mk = -> $x is rw { $x = "s" };
    throws-like { $mk($v) }, X::TypeCheck::Assignment,
        'a pointy rw parameter keeps the type constraint';
    is $v, 1, 'and the failed store leaves the local unchanged';
}
