use Test;

# `.=method` stores its result in the Scalar the topic holds, so a List there
# is one item, as after `$_ = ...`.

plan 6;

for [[1, 2],] { .=List; is .raku, '$(1, 2)', 'a loop topic' }
for [[1, 2],] { $_ .= List; is .raku, '$(1, 2)', 'written with $_' }
my $x = [1, 2];
given $x { .=List }
is $x.raku, '$(1, 2)', 'a given topic writes its variable';
my %h = a => [1, 2];
.=List for %h.values;
is %h<a>.raku, '$(1, 2)', 'hash values';
my @a = [1, 2], [3, 4];
.=reverse for @a;
is-deeply @a.map(*.List).List, ((2, 1), (4, 3)), 'array elements';
my @b = 1, 2;
given @b { .=reverse }
is-deeply @b, [2, 1], 'a whole array is assigned to';
