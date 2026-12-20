use Test;

# #22931: two closures of one capture shape list their captures in their
# env's iteration order, which need not agree. The debug build's check of a
# memoized capture-shape plan against a fresh build compared them in order and
# died ("a capture-shape plan disagrees with a fresh build") on the second
# loop iteration.

plan 2;

{
    my @seen;
    for ^3 {
        my $s = (1..10).map({ $_ });
        my @r = (^2).map: -> $t { [+] (^5).map({ $s[$t] }) };
        my @w = (^2).map: -> $t { [+] (^5).map({ $t }) };
        @seen.push: "@r[] / @w[]";
    }
    is-deeply @seen, ['5 10 / 0 5' xx 3].flat.Array,
        'a nested map closure reused across loop iterations';
}

{
    my @bad;
    for ^5 {
        my $s = (1..500).map(* * 2);
        $s.cache;
        my @r = await (^4).map: -> $t { start { [+] (^50).map({ $s[$t * 50 + $_] }) } };
        my @want = (^4).map: -> $t { [+] (^50).map({ ($t * 50 + $_ + 1) * 2 }) };
        @bad.push: @r.join(',') unless @r eqv @want;
    }
    is @bad.elems, 0, 'the same closures run from start blocks';
}
