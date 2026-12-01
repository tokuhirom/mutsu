use Test;

# `.key` / `.value` on a Pair held in a variable compile to `CallMethodMut`;
# the Pair accessor lane answers them in front of the full path (#8673).
# Each case pins what that full path would have answered.

plan 10;

{
    my $p = 'k' => 'v';
    is $p.key, 'k', '.key on a Pair variable';
    is $p.value, 'v', '.value on a Pair variable';
}

{
    my @seen;
    for (a => 1, b => 2) {
        @seen.push: .key ~ '=' ~ .value;
    }
    is @seen.join(','), 'a=1,b=2', '.key / .value on the topic';
}

{
    my $x = 1;
    my $p = a => $x;
    $p.value = 42;
    is $x, 42, '.value is the container the Pair holds';
}

{
    my $x = 1;
    my $p = a => $x;
    sub bump(\v) { v = v + 1 }
    bump($p.value);
    is $x, 2, 'a sigilless parameter binds the value container';
}

{
    my $b = BagHash.new(<a a b>);
    for $b.pairs -> $p {
        $p.value++ if $p.key eq 'a';
    }
    is $b<a>, 3, "a mutable Bag's pair writes the live weight";
}

{
    class Holder {
        has $.p;
        method k { $!p.key }
        method v { $!p.value }
    }
    my $h = Holder.new(p => 'x' => 7);
    is $h.k, 'x', '.key on an attribute receiver';
    is $h.v, 7, '.value on an attribute receiver';
}

{
    my $p = 'n' => 5;
    is $p.value.WHAT.^name, 'Int', '.value answers the held value';
    my $q = 'n' => Nil;
    ok $q.value === Nil, '.value of a Nil-valued Pair';
}

