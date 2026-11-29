use Test;

# A `.pairs`/`.antipairs` loop hands each parameter a Pair that wraps the
# element. A rw parameter (`\p`) must not be written back
# over the element: the loop used to leave `@a` holding its own Pairs (#19485,
# PDF's ASCIIHex filter iterating `@HexEnc.pairs -> \hi`).

plan 9;

{
    my @a = 1, 2;
    for @a.pairs -> \p { }
    is-deeply @a, [1, 2], 'for @a.pairs -> \p leaves @a alone';
}

{
    my uint8 @a = 1, 2;
    for @a.pairs -> \p { }
    is-deeply @a.List, (1, 2), 'a native uint8 source is left alone too';
}

{
    my @a = 1, 2;
    for @a.antipairs -> \p { }
    is-deeply @a, [1, 2], 'for @a.antipairs -> \p leaves @a alone';
}

{
    my $a = [1, 2];
    for $a.pairs -> \p { }
    is-deeply $a, [1, 2], 'for $a.pairs -> \p leaves the itemized array alone';
}

{
    my %h = a => 1;
    for %h.pairs -> \p { }
    is-deeply %h, {a => 1}, 'for %h.pairs -> \p leaves %h alone';
}

{
    my @a = 1, 2;
    my @seen;
    for @a.pairs -> \h {
        for @a.pairs -> $q { @seen.push: h.key => $q.value }
    }
    is-deeply @seen, [0 => 1, 0 => 2, 1 => 1, 1 => 2],
        'a nested loop over the same .pairs sees the plain values';
}

{
    my @a = 1, 2;
    for @a.pairs -> \p { p.value = p.value * 10 }
    is-deeply @a, [10, 20], 'a write through p.value still reaches the element';
}

# The PDF shape: the source is a module-level uppercase array read from a sub.
BEGIN my uint8 @ENC = map *.ord, '0' .. '2';
sub table() {
    my uint8 @dec['2'.ord + 1; '2'.ord + 1];
    for @ENC.pairs -> \hi {
        for @ENC.pairs { @dec[hi.value; .value] = hi.key * 3 + .key }
    }
    (@dec['1'.ord; '2'.ord], @dec['2'.ord; '0'.ord])
}
is-deeply table(), (5, 6), 'a 2-D table filled from @ENC.pairs';
is-deeply table(), (5, 6), 'and again: @ENC is unchanged';
