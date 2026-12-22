use Test;

plan 11;

my $n = 0;
my $l = (1, 2, 3).map({ $n++; $_ }).List;
is $n, 0, '.List runs nothing';
is $l[0], 1;
is $n, 1, 'reading one element runs the callback once';
is $l.elems, 3;
is $n, 3, '.elems runs the rest';
is $l.^name, 'List';
is-deeply $l, (1, 2, 3), 'still readable';

$n = 0;
my $g = (1 .. 5).grep({ $n++; $_ > 1 }).List;
is $g[0], 2;
is $n, 2, 'grep pulls up to the first match';

my $s = (1, 2, 3).map({ $_ });
my $first = $s.List;
is $first.elems, 3;
throws-like { $s.List }, X::Seq::Consumed, '.List consumes the Seq';
