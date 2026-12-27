# `$s = @a.sort` puts @a's elements in containers that $s shares. Formatting
# and hyper operators read through them.
use Test;

plan 21;

my @a = 3, 1.5, 2e0, 5, 4;
my $kept = @a.sort;
is @a.fmt('%d'), '3 1 2 5 4', '.fmt';
is @a.fmt('%.1f', '/'), '3.0/1.5/2.0/5.0/4.0', '.fmt with a separator';
is sprintf('%d %s %d %d %d', @a), '3 1.5 2 5 4', 'sprintf';
is-deeply (@a «+» 1).List, (4, 2.5, 3e0, 6, 5), '«+» with a number';
is-deeply (@a »*« @a).List, (9, 2.25, 4e0, 25, 16), '»*« with itself';
is-deeply (@a »<» 3).List, (False, True, True, False, False), 'a comparison';
is-deeply (10 «-« @a).List, (7, 8.5, 8e0, 5, 6), 'a number on the left';
@a[0] = 7;
is @a.fmt('%d'), '7 1 2 5 4', 'the element as it is now';
is (@a «+» 1)[0], 8, '... for a hyper operator';
is $kept.elems, 5, 'the kept Seq';

# Elements that are no plain numbers.
my @m = 'x', [1, 2], 3, True;
my $k2 = @m.reverse;
is @m.fmt('%s'), 'x 1 2 3 True', 'a nested array';
is @m.fmt('%s', '-'), 'x-1-2-3-True', '... with a separator';
is-deeply (@m[1, 2] «+» 1), ([2, 3], 4), 'hyper goes into a nested array';
my @s = '1', '2', '10';
my $k3 = @s.sort;
is-deeply (@s «+» 1).List, (2, 3, 11), 'strings as numbers';
is @s.fmt('%03d'), '001 002 010', 'strings under %d';

class C { method Str { 'cee' }; method Numeric { 42 }; method Int { 42 } }
my @c = C.new, C.new;
my $k4 = @c.reverse;
is sprintf('%s %d', @c), 'cee 42', 'objects in sprintf';
is-deeply (@c «+» 1).List, (43, 43), 'objects under a hyper operator';

my @p = (a => 1), (b => 2);
my $k5 = @p.reverse;
is @p.fmt('%s=%s', ';'), 'a=1;b=2', 'pairs';

# A hash in an element, and an unset one.
my @h = { a => 1 }, 5;
my $k6 = @h.reverse;
is @h.fmt('%s').contains('5'), True, 'a hash element';
throws-like { (@a, 'x')[1] «+» 1 }, X::Str::Numeric, 'no number';

{
    my @z = 1, 0;
    my $k7 = @z.sort;
    is-deeply (@z «+» @z).List, (2, 0), 'both sides the same array';
}
