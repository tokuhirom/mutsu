use Test;

plan 5;

# `else -> $y is rw` binds the condition's container even when the clause
# before it declared its own simple `-> $q` (#21208).
{
    my $x = 0;
    if $x { } elsif $x -> $q { } else -> $y is rw { $y = 4 }
    is $x, 4, 'else -> $y is rw after elsif -> $q writes the condition';
}

{
    my $z = 0;
    if $z -> $q { } else -> $y is rw { $y = 5 }
    is $z, 5, 'else -> $y is rw after if -> $q writes the condition';
}

{
    my $v = 0;
    if 0 { } elsif $v -> \q { } else -> $y is rw { $y = 6 }
    is $v, 6, 'after a sigilless elsif binding too';
}

{
    my $w = 3;
    my $seen;
    if 0 { } elsif $w -> $q { $seen = $q } else -> $y is rw { $y = 4 }
    is $seen, 3, 'the elsif clause still sees its own binding';
    is $w, 3, 'and the else clause does not run';
}
