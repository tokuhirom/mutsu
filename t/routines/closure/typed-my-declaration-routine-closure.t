use Test;

# A routine with a closure literal anywhere in it (`.sort({...})`,
# `*.Int`), or a string literal spelled like one of its variables, still
# declares, captures and type-checks its typed `my` variables correctly.

plan 8;

sub collect(@e) {
    my @fs;
    for @e.sort({ $_ }) -> $c {
        my Int $x = $c;
        @fs.push({ $x * 10 });
    }
    @fs.map({ .() }).List
}
is-deeply collect((2, 0, 1)), (0, 10, 20), 'each closure keeps its own iteration variable';

sub bump() {
    my @r = (1, 2).map(*.Int);
    my Int $y = 5;
    my &g = { $y++ };
    g();
    $y
}
is bump(), 6, 'a closure writes back to a typed variable';

sub unset() {
    my @r = (1, 2).map({ $_ });
    my Int $z;
    $z
}
ok unset() === Int, 'an uninitialized typed variable holds its type object';

sub bad() {
    my @r = (1, 2).map({ $_ });
    my Int $w = 1;
    $w = "x";
    CATCH { default { return .^name } }
}
is bad(), 'X::TypeCheck::Assignment', 'the type check still fires';

sub evaled() {
    my @r = (1, 2).map({ $_ });
    my Int $v = 3;
    EVAL q[$v]
}
is evaled(), 3, 'EVAL sees the typed variable';

sub flags(@e) {
    my Str @flags;
    my Int $total = 0;
    for @e -> $c {
        my Int $overspent = $c - 1;
        @flags.push('overspent') if $overspent > 0;
        $total += $overspent;
    }
    ($total, @flags.elems)
}
is-deeply flags((1, 2, 3)), (3, 2), 'a string spelled like a variable leaves the variable alone';

sub per-iteration(@e) {
    my @seen;
    for @e -> $c {
        my Int $k = $c;
        @seen.push((1..2).map({ $k }).head);
    }
    @seen.List
}
is-deeply per-iteration((4, 5, 6)), (4, 5, 6), 'a closure in the loop body reads the current value';

sub reassigned(@e) {
    my $s = 0;
    for @e.sort({ $_ }) -> $c {
        my Int $acc = 0;
        $acc += $_ for 1..$c;
        $s += $acc;
    }
    $s
}
is reassigned((1, 2, 3)), 10, 'a typed variable is fresh on each iteration';
