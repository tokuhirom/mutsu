use Test;

# The parameter of a block that .map, .grep or .first runs is a new variable,
# whatever a caller of the enclosing block calls its own parameters.

plan 11;

sub with-x($x, &code) { code($x) }

with-x 1, -> $ {
    my @c = 1, 2;
    @c.map(-> $x is rw { $x *= 2 }).sink;
    is @c, [2, 4], '.map, `is rw`, `*=`';
    @c.map(-> $x is rw { $x .= succ }).sink;
    is @c, [3, 5], '... `.=`';
    @c.map(-> $x is rw { { $x += 1 }() }).sink;
    is @c, [4, 6], '... in a nested block';
    map -> $x is rw { $x min= 5 }, @c;
    is @c, [4, 5], 'the sub map';
    @c.grep(-> $x is rw { $x -= 1 }).sink;
    is @c, [3, 4], '.grep';
    @c.first(-> $x is rw { $x *= 2; False });
    is @c, [6, 8], '.first';
    is @c.map(-> $x is copy, $y { $x += $y }), (14,), '`is copy`, two parameters';
}

for 1 -> $x {
    with-x $x, -> $ {
        my @c = 1, 2;
        @c.map(-> $x is rw { $x *= 2 }).sink;
        is @c, [2, 4], 'a caller in a for loop';
    }
}

# What is readonly stays so.

with-x 1, -> $ {
    my @c = 1, 2;
    dies-ok { @c.map(-> $x { $x *= 2 }).sink }, 'a plain parameter is readonly';
    is @c, [1, 2], '... and nothing was written';
}

sub after($x) {
    my @c = 1, 2;
    @c.map(-> $x is rw { $x *= 2 }).sink;
    try { $x *= 3 }
    $x
}
is after(5), 5, 'the enclosing parameter is readonly again after the loop';
