use Test;

# A `for` loop's capture parameter binds a Capture (#22777). Each
# expectation is rakudo 2026.11's.

plan 8;

{
    my @seen;
    for 1, 2 -> |c { @seen.push: c.raku }
    is-deeply @seen, ['\(1)', '\(2)'], 'a lone `|c` holds the element as a Capture';
    @seen = ();
    for 1, 2 -> |c { @seen.push: c[0] }
    is-deeply @seen, [1, 2], '`c[0]` is the element';
    @seen = ();
    for 1, 2 -> |c { @seen.push: c.list }
    is-deeply @seen, [(1,), (2,)], '`c.list`';
    isa-ok (for 1 -> |c { c })[0], Capture, 'the value is a Capture';
}

{
    my @seen;
    for 1, 2, 3 -> $a, |c { @seen.push: ($a, c.raku) }
    is-deeply @seen, [(1, '\()'), (2, '\()'), (3, '\()')],
        'after a positional the capture holds nothing';
    @seen = ();
    for 1, 2, 3 -> $a, |c { @seen.push: c.elems }
    is-deeply @seen, [0, 0, 0], 'its `.elems` is 0';
}

is-deeply (for 1, 2 -> |c { c.raku }), ('\(1)', '\(2)'), 'a `for` expression';
is-deeply (do for 1, 2 -> $a, |c { $a }), (1, 2), 'a `do for` expression';
