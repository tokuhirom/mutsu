use Test;

# `Pair.freeze` marks the Pair's value container read-only. The mark belongs
# to that container: a container made later, after the frozen one is gone,
# is writable even when the allocator hands it the same address (#21146).

plan 3;

for ^300 {
    my $p = Pair.new("k", my $ = 1);
    $p.freeze;
}

my $typed = 0;
for ^300 {
    my $p = Pair.new("foo", my Int $);
    $p.value = 42;
    $typed++ if $p.value == 42;
}
is $typed, 300, 'fresh typed containers are writable after frozen ones die';

my $plain = 0;
for ^300 {
    my $x = 0;
    my $p = Pair.new("foo", $x);
    $p.value = 7;
    $plain++ if $x == 7;
}
is $plain, 300, 'fresh aliased containers are writable after frozen ones die';

my $p = Pair.new("k", my $ = 1);
$p.freeze;
throws-like { $p.value = 2 }, X::Assignment::RO, 'a live frozen Pair stays frozen';
