use v6;
use Test;

# Each activation of a `my` declaration (a loop iteration, a call) is its own
# container, so its `.VAR` reflects that container and not one cached from an
# earlier activation of a same-named variable (#22127).

plan 5;

{
    my (@which, @keep);
    for ^3 { my $x = $_; @which.push: $x.VAR.WHICH; @keep.push: $x.VAR }
    is @which.unique.elems, 3, 'each loop iteration reflects its own container';
}

{
    # `@keep` holds each call's container, so the ids compared are of
    # live containers.
    my @keep;
    sub s  { my $x = 1; @keep.push: $x.VAR; $x.VAR.WHICH }
    sub s2 { my $x = 1; @keep.push: $x.VAR; $x.VAR.WHICH }
    is (s(), s(), s2()).unique.elems, 3,
        'each call, and a sibling sub, reflects its own container';
}

{
    my $y = 5;
    ok $y.VAR.WHICH eqv $y.VAR.WHICH, 'one activation keeps one identity';
    $y = 6;
    ok $y.VAR.WHICH eqv $y.VAR.WHICH, 'and keeps it across a write';
}

{
    my @names;
    for ^2 { my $x = $_; @names.push: $x.VAR.name }
    is @names.join(','), '$x,$x', 'the reflection still names the variable';
}
