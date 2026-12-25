use Test;

# `%h X+= ...` assigns the list of results back to the hash's pairs, which
# are not containers; the values are reached through a subscript.

plan 6;

my %e;
%e X+= 1;
is %e.elems, 0, 'X+= on an empty hash';
%e Z~= 1;
is %e.elems, 0, 'Z~= on an empty hash';

my %h = a => 1, b => 2;
%h<a b> Z+= 10, 20;
is-deeply %h, (my % = a => 11, b => 22), 'Z+= through a hash slice';

%h.values X+= 1;
is-deeply %h, (my % = a => 12, b => 23), 'X+= through .values';

my @a = 1, 2, 3;
@a[0, 1] X[+=] 10;
is-deeply @a, [11, 12, 3], 'bracketed X[+=] through an array slice';
@a[0, 1] Z+= 1, 2;
is-deeply @a, [12, 14, 3], 'Z+= through an array slice';
