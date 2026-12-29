use Test;

plan 20;

my $n = 0;
my $s = (1..4).map({ $n++; $_ * 2 });
sub read-one(+@a) {
    is @a.^name, 'List', 'a single Seq binds as a List';
    is $n, 0, 'binding and type introspection do not run the block';
    is @a[0], 2, 'first element';
    is $n, 1, 'only one element was read';
    is @a[0], 2, 'a second look finds the same element';
    is $n, 1, 'the cached element is reused';
}
read-one($s);
is $n, 1, 'returning leaves the rest unread';
is $s.join, '2468', 'the caller can read the entire sequence';
is $n, 4, 'each element was computed once';

my $seen = 0;
sub keep(+@a) { @a }
my $kept = keep((1..6).grep({ $seen++; $_ %% 2 }));
is $seen, 0, 'returning the List does not run grep';
is $kept[1], 4, 'a later read pulls through the second match';
is $seen, 4, 'grep stops at that match';
is $kept.join, '246', 'the rest is available';

my $calls = 0;
sub kind(+a) { a.^name }
is kind((1..3).map({ $calls++; $_ })), 'Seq', 'a sigilless parameter keeps the Seq';
is $calls, 0, 'a sigilless parameter can leave it unread';

sub copied(+@a is copy) { @a.^name }
is copied((1..3).map({ $calls++; $_ })), 'Array', 'a copy has its own Array';
is $calls, 3, 'copying reads the source at binding';

my $taken = 0;
my $g = gather for 1..3 { $taken++; take $_ }
sub read-head(+@a) { @a.head }
is read-head($g), 1, 'a gather supplies its first element';
is $taken, 1, 'the rest of the gather is still suspended';
is $g.join, '123', 'the caller shares the gathered prefix';
