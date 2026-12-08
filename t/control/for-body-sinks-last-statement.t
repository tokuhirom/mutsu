use Test;

# A `for` loop in sink context sinks the last statement of its body: also
# when the body has a `CATCH`/`CONTROL` phaser, and when it runs again
# through `&?BLOCK` (#20450).

plan 6;

{
    my @seen;
    for 1 { (1, 2).map({ @seen.push($_) }) }
    is-deeply @seen, [1, 2], 'a lazy map as the tail of a plain body';
}

{
    my @seen;
    for 1 { CATCH { default { } }; (1, 2).map({ @seen.push($_) }) }
    is-deeply @seen, [1, 2], 'as the tail of a body with a CATCH';
}

{
    my @seen;
    for 1 { CATCH { default { } }; (1, 2).map({ @seen.push($_) }) if True }
    is-deeply @seen, [1, 2], 'with a statement modifier, next to a CATCH';
}

{
    my @seen;
    for 1 { CONTROL { default { } }; (3, 4).map({ @seen.push($_) }) }
    is-deeply @seen, [3, 4], 'next to a CONTROL';
}

{
    my @s;
    for (1, [2, [3, 4]]) { if $_ ~~ Array { .map(&?BLOCK) } else { @s.push($_) } }
    is-deeply @s, [1, 2, 3, 4], 'a walk through .map(&?BLOCK) descends every level';
}

{
    my @r = do for 1, 2 { CATCH { default { } }; $_ * 10 };
    is-deeply @r, [10, 20], 'a loop whose values are wanted still yields them';
}
