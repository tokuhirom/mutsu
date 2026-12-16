use Test;
use MONKEY-TYPING;
my @a = 1, 2, 3;
my %h = a => 1, b => 2;
my ($n, $m, $e, $k);
for ^300 { $n = @a.elems; $m = %h.elems; $e = @a.end; $k = %h.keys.sort.join(',') }
is $n, 3, '@a.elems in a loop';
is $m, 2, '%h.elems in a loop';
is $e, 2, '@a.end in a loop';
is $k, 'a,b', '%h.keys in a loop';
my @grow;
my @seen;
for ^5 { @grow.push($_); @seen.push(@grow.elems) }
is @seen.join(','), '1,2,3,4,5', 'the answer follows the array as it grows';
role R { method elems { 42 } }
my @r = 1, 2;
my @got;
for ^3 { @got.push(@r.elems) }
@r does R;
for ^3 { @got.push(@r.elems) }
is @got.join(','), '2,2,2,42,42,42', 'a role composed onto the array answers once composed';
my @l = lazy 1..*;
my $lz;
for ^3 { $lz = @l.is-lazy }
ok $lz, 'is-lazy on a lazy array';
done-testing;
