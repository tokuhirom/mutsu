use Test;

# The right side of `xx` and `x` counts the elements of a list, also of one that
# has not been read yet.

plan 21;

my @s = 1, 2, 3;

is-deeply (7 xx @s.map({ $_ })).List, (7, 7, 7), 'xx with a .map';
is-deeply (7 xx @s.grep(* > 1)).List, (7, 7), 'xx with a .grep';
is (7 xx gather { take 1; take 2 }).elems, 2, 'xx with a gather';
is (7 xx @s.map({ $_ }).grep(* > 2)).elems, 1, 'xx with a .grep of a .map';
is (7 xx @s.map({ $_ % 2 }).unique).elems, 2, 'xx with a .unique of a .map';
is (7 xx @s.grep(* > 5)).elems, 0, 'an empty one gives nothing';

my $i = 0;
my @r = $i++ xx @s.map({ $_ });
is-deeply @r, [0, 1, 2], 'the left side runs once for each';
is ({ 1 } xx @s.map({ $_ })).elems, 3, 'xx with a block on the left';
is-deeply 100.map({ |(0 xx .comb.grep(0)) }).List, (0, 0), 'xx inside a .map block';

is "ab" x @s.grep(* > 1), 'abab', 'x with a .grep';
is "ab" x @s.map({ $_ }), 'ababab', 'x with a .map';
is "ab" x gather { take 1; take 2 }, 'abab', 'x with a gather';

is ([xx] 7, @s.map({ $_ })).elems, 3, '[xx] with a .map';
is ([x] 'ab', @s.grep(* > 1)), 'abab', '[x] with a .grep';
is (@s.map({ $_ }) Rxx 7).elems, 3, 'Rxx with a .map';

my $kept = @s.map({ $_ * 2 });
is (7 xx $kept).elems, 3, 'xx with a Seq in a variable';

my $runs = 0;
my @once = 7 xx @s.map({ $runs++; $_ });
is $runs, 3, 'the block runs once for each element';
is @once.elems, 3, 'and its elements are counted';

is (7 xx ("a" .. "c")).elems, 3, 'xx with a Range of strings';
is "ab" x ("a" .. "c"), 'ababab', 'x with a Range of strings';
is (7 xx (1.5 .. 3.5)).elems, 3, 'xx with a Range of Rats';
