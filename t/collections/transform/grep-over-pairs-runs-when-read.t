use Test;

# `.grep` on a hash, a set or one plain value runs its matcher when the answer
# is read, as it does on an array.

plan 13;

sub not-called($invocant, $what) {
    my $called = 0;
    my $seq = $invocant.grep({ $called++; True });
    is $called, 0, "$what: the matcher waits";
    $seq.elems;
    ok $called, "$what: ... until the answer is read";
}

not-called {a => 1}, 'a hash in a scalar';
not-called set(1, 2), 'a set';
not-called "abc", 'a string';
not-called (a => 1), 'a pair';

{
    my $h = {a => 1, b => 2};
    .value++ for $h.grep(*.value > 1);
    is-deeply $h, ${a => 1, b => 3}, 'a loop over the answer writes the hash';
}
{
    my $h = {a => 1};
    $h.grep({ .value++ });
    is $h<a>, 2, 'a call whose answer nobody takes runs';
}
{
    my $h = {a => 1, b => 2};
    is $h.grep(*.value > 1).map(*.key).join, "b", 'a map over the answer';
    is $h.grep(*.value > 1, :k).elems, 1, 'the adverbs still work';
    my @seen = gather { my @r = $h.grep({ take .key; True }) };
    is @seen.sort.join, "ab", 'a take in the matcher';
}
