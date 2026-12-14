use Test;

# A closure's own `my` variables live and die with each call: after the
# call they are not visible in the caller, and a same-named binding of the
# caller is neither replaced nor deleted, including across recursion
# (#8540) and calls through `map`.

plan 9;

{
    my $f = sub ($n) { my $tmp = $n * 2; $tmp + 1 };
    is $f(3), 7, 'the closure returns its local-derived value';
    is $f(4), 9, 'and a second call starts from a fresh local';
    nok (try EVAL '$tmp; 1'), 'the local is not visible after the call';
}

{
    my $tmp = 'caller';
    my $f = -> $n { my $tmp = $n; $tmp ~ '!' };
    is $f('x'), 'x!', 'a closure local shadows the caller name inside';
    is $tmp, 'caller', 'the caller binding of that name survives the call';
}

{
    my $acc = 'outer';
    my &rec;
    &rec = sub ($n) {
        my $acc = "level$n";
        $n > 0 ?? rec($n - 1) ~ ",$acc" !! $acc
    };
    is rec(3), 'level0,level1,level2,level3',
        'each recursive call keeps its own local';
    is $acc, 'outer', 'recursion leaves the caller binding alone (#8540)';
}

{
    my $seen = 'kept';
    my @r = (1..3).map(-> $x { my $seen = $x * 10; $seen });
    is @r.join(','), '10,20,30', 'a map block local is per call';
    is $seen, 'kept', 'and the caller binding survives the map';
}
