use Test;

# `$x ~~ s:g///` answers the list of its matches, not an item (#24686).

plan 12;

my $u = 'aabb';
my @x = ($u ~~ s:g/a/w/);
is @x.elems, 2, 'an array takes the matches one by one';
is @x.map(*.from).join(','), '0,1', '... which are the matches';
is $u, 'wwbb', '... of the substitution that was made';

$u = 'aabb';
my $seen = 0;
$seen++ for $u ~~ s:x(2)/b/w/;
is $seen, 2, 'a loop over an s:x(2)';

$u = 'aabb';
is ($u ~~ s:nth(1, 2)/a/w/).raku.substr(0, 1), '(', 's:nth with two places answers a list too';

$u = 'aabb';
is ($u ~~ s:g/z/w/).raku, '()', 'no match answers the empty list';

$u = 'aabb';
my ($a, $b) = ($u ~~ s:g/a/w/);
is $b.from, 1, 'a list assignment takes the matches';

$_ = 'aabb';
my @topic = $_ ~~ s:g/a/w/;
is @topic.elems, 2, 'on the topic itself';

$u = 'aabb';
$u ~~ s:g/a/w/;
my @slash = $/;
is @slash.elems, 1, '$/ holds the list as an item';

$_ = 'aabb';
my @bare = s:g/a/w/;
is @bare.elems, 1, 'and so does an s:g without a smartmatch';

$u = 'aabb';
isa-ok ($u ~~ s/a/w/), Match, 'a plain s/// answers one match';
nok ($u ~~ s:g/z/w/), 'an empty list is false';
