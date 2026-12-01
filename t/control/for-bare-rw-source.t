use Test;

plan 5;

sub sb(\o) { o = 'w' }
sub rw($x is rw) { $x = 'r' }

throws-like { for (1, 2) { rw($_) } }, X::Parameter::RW,
    'a literal-list item is not a writable argument';
throws-like { for 1..2 { sb($_) } }, X::Assignment::RO,
    'a range item stays readonly through a sigilless argument';

my @a = 1, 2;
my $w = 0;
for (@a, 5).flat { try { sb($_); $w++ } }
is "$w|{@a.join(',')}", '2|w,w',
    'flat preserves array element aliases and leaves a bare value readonly';

my @b = 1, 2;
for @b.flat { sb($_) }
is @b.join(','), 'w,w', 'Array.flat hands out element aliases';

my @c = 1, 2;
for flat(@c) { sb($_) }
is @c.join(','), 'w,w', 'flat routine hands out element aliases';
