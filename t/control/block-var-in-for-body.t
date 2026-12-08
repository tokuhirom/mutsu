use Test;

# `&?BLOCK` in a `for` body names that body, also next to a `CATCH` phaser
# and when the loop runs inside a closure or a `start` block (#20449).

plan 7;

{
    my $n = 0;
    for 1 {
        CATCH { default { flunk "died: {.message}" } }
        $n++;
        &?BLOCK(5) if $n < 3;
    }
    is $n, 3, '&?BLOCK(...) in a body with a CATCH';
}

{
    my @c;
    for (1, [2, 3]) {
        CATCH { default { flunk "died: {.message}" } }
        if $_ ~~ Array { .map(&?BLOCK).eager } else { @c.push($_) }
    }
    is-deeply @c, [1, 2, 3], '.map(&?BLOCK) next to a CATCH';
}

{
    my @s;
    sub walk() { for (1, [2, 3]) { if $_ ~~ Array { .map(&?BLOCK).eager } else { @s.push($_) } }; 0 }
    walk();
    is-deeply @s, [1, 2, 3], 'in a routine';
}

{
    my @s;
    my &c = { for (1, [2, [3]]) { if $_ ~~ Array { .map(&?BLOCK).eager } else { @s.push($_) } }; 0 };
    c();
    is-deeply @s, [1, 2, 3], 'in a block: not the enclosing block';
}

{
    my @s;
    await start { for (1, [2, 3]) { if $_ ~~ Array { .map(&?BLOCK).eager } else { @s.push($_) } }; 0 };
    is-deeply @s, [1, 2, 3], 'in a start block';
}

{
    my @s;
    my &c = {
        for (1, [2]) { if $_ ~~ Array { .map(&?BLOCK).eager } else { @s.push($_) } };
        @s.push(&?BLOCK === &c ?? 'outer' !! 'other');
    };
    c();
    is-deeply @s, [1, 2, 'outer'], 'the enclosing block keeps its own &?BLOCK after the loop';
}

{
    my @s;
    for 1, 2 { my $b = { &?BLOCK }; @s.push($b() === $b) }
    is-deeply @s, [True, True], 'a nested closure keeps its own &?BLOCK';
}
