use Test;

# The Lists `.rotor` and `.batch` cut hold the containers of the array, so a
# callback that is given one writes the array through it, whichever way it
# goes over the List.

plan 13;

sub written(&go) {
    my @a = 1, 2;
    go(@a);
    @a.raku
}

is written(-> @a { @a.rotor(1).map({ .map({ $_ = 5 }).eager }).eager }), '[5, 5]', '.map in a .map';
is written(-> @a { @a.rotor(2).map({ .map({ $_++ }).eager }).eager }), '[2, 3]', '... over rows of two';
is written(-> @a { @a.batch(1).map({ .map({ $_ = 5 }).eager }).eager }), '[5, 5]', '... over a batch';
is written(-> @a { @a.combinations(1).map({ .map({ $_ = 5 }).eager }).eager }), '[5, 5]', '... over combinations';
is written(-> @a { @a.rotor(1).map({ .grep({ $_ = 5 }).eager }).eager }), '[5, 5]', '.grep in a .map';
is written(-> @a { @a.rotor(1).map({ for .list { $_ = 5 } }).eager }), '[5, 5]', 'for .list in a .map';
is written(-> @a { @a.rotor(1).map({ for .values { $_ = 5 } }).eager }), '[5, 5]', 'for .values in a .map';
is written(-> @a { @a.rotor(1).map({ $_++ for @$_ }).eager }), '[2, 3]', 'a statement modifier in a .map';

is written(-> @a { @a.rotor(1).map(-> $r { $r[0]++ }).eager }), '[2, 3]', 'an element of a parameter';
is written(-> @a { @a.rotor(1).map(-> $r { $r.map({ $_ = 5 }).eager }).eager }), '[5, 5]', '.map of a parameter';
is written(-> @a { @a.rotor(1).map(-> @r { @r.map({ $_ = 5 }).eager }).eager }), '[5, 5]', '.map of an array parameter';
is written(-> @a { @a.rotor(1).map(-> $r { for @$r <-> $x { $x = 5 } }).eager }), '[5, 5]', 'a loop with a writable parameter';

is written(-> @a { @a.rotor(1).map({ .map({ $_ + 1 }).eager }).eager }), '[1, 2]', 'a callback that only reads';
