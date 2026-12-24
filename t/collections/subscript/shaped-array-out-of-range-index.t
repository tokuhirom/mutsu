use Test;

# An index outside a shaped array is an error in every operation that names
# an element, computed (`*-3`), negative and listed indices included (#23527).

plan 22;

sub refused(&code, $index, $dim, $desc) {
    throws-like &code, Exception,
        message => "Index $index for dimension $dim out of range (must be 0..1)", $desc;
}

my @one[2] = 1, 2;
refused { @one[*-3] },          -1, 1, 'read of *-3';
refused { @one[*-3] = 1 },      -1, 1, 'assignment to *-3';
refused { @one[0, 5] },          5, 1, 'a slice';
refused { @one[0, 5]:k },        5, 1, ':k of a slice';
refused { @one[0, 5]:kv },       5, 1, ':kv of a slice';
refused { @one[5]:!p },          5, 1, ':!p of an index';
is-deeply (@one[5]:p).List, (), 'but :p of a lone index leaves it out';
refused { @one[5]:delete },      5, 1, ':delete';
is-deeply (@one[0, 5]:exists).List, (True, False), ':exists answers instead';
is-deeply @one[*-1], 2, '*-1 is the last element';
is-deeply @one[^2].List, (1, 2), 'a range inside is a slice';

my @two[2;2] = (1, 2), (3, 4);
my $minus = -1;
refused { @two[*-3;0] },        -1, 1, 'read of *-3 in the first dimension';
refused { @two[0;*-3] },        -1, 2, 'read of *-3 in the second dimension';
refused { @two[$minus;0] },     -1, 1, 'read of a negative index';
refused { @two[0;$minus] = 1 }, -1, 2, 'assignment to a negative index';
refused { @two[7;7] },           7, 2, 'the last dimension is looked at first';
refused { @two[*;5] },           5, 2, 'every row of a column outside';
refused { @two[(0, 5);0] },      5, 1, 'a listed index';
refused { my $ = quietly say @two[5;0] }, 5, 1, 'as an argument of a call';
refused { @two[5;0]:delete },    5, 1, ':delete in two dimensions';
is @two[*-1;*-1], 4, '*-1 in both dimensions';

my int @native[2;2];
refused { @native[4;4] },        4, 2, 'a native array';
