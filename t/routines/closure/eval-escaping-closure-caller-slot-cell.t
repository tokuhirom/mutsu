use Test;

# #20858: a closure an EVAL creates over a caller lexical boxes that lexical
# into a shared cell in the env; the caller's slot now takes the same cell,
# so later reads and writes in the caller (`++`, `+=`, `=`) and the closure
# agree (ADR-0097 §15 env/slot invariant).

plan 5;

{
    my $w = 1;
    my $cl;
    EVAL q[$cl = { $w }];
    $w++;
    $w += 10;
    is $cl(), 12, 'the closure sees ++ and += made after the EVAL';
    is $w, 12, 'the caller reads its own updated value';
}

{
    my $w = 1;
    my $cl;
    EVAL q[$cl = { $w }];
    is $w, 1, 'a read right after the EVAL';
    $w = 5;
    is $cl(), 5, 'the closure sees a later assignment';
}

sub f {
    my $v = 1;
    my $c;
    EVAL q[$c = sub { $v }];
    $v++;
    $c()
}
is f(), 2, 'the same inside a routine';
