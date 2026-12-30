use Test;

# The gist of an array reads no more of an element that is a lazy Seq than it
# shows.

plan 8;

{
    my @a = 0, gather { loop { take 1 } };
    my $gist = @a.gist;
    ok $gist.starts-with('[0 (1 1 1'), 'an endless gather';
    ok $gist.ends-with('...)]'), 'cut with dots';
    is @a[1][150], 1, 'it can still be read';
}
{
    my @a = 0, (1..Inf, 5).flat;
    ok @a.gist.starts-with('[0 (1 2 3'), 'an endless flat';
}
{
    my @a = 0, gather { for ^150 { take $_ } };
    ok @a.gist.ends-with('99 ...)]'), 'a long gather is cut after 100';
    is @a[1].sum, 11175, 'and keeps all its elements';
}
{
    my @a = 0, gather { take 1; take 2 };
    is @a.gist, '[0 (1 2)]', 'a short gather';
}
ok (a => gather { loop { take 1 } }).gist.starts-with('a => (1 1'), 'a pair';
