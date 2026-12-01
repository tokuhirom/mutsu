use Test;

plan 6;

enum Square (1..8 X[R~] "a".."h");
is a1.Str, 'a1', 'a generated value is a bare term';
is e1.Str, 'e1', 'another generated value is a bare term';
is Square::h8.Str, 'h8', 'a generated value is package qualified';

enum Coordinate ("x".."y" X~ 1..2);
is x1.Str, 'x1', 'a generated name also works with X~';
is y2.Str, 'y2', 'the last generated X~ name is registered';

my @values = Square.keys;
is @values.elems, 64, 'the runtime still evaluates the complete enum body';
