use Test;

# `temp $b<a>` names a key: the subscript in braces or angles is associative
# whatever the scalar holds.
plan 8;

my $b = BagHash.new(<a a b>);
{ temp $b<a> = 9; is $b<a>, 9, 'temp stores a weight' }
is $b<a>, 2, 'and restores it';
{ temp $b<a> += 4; is $b<a>, 6, 'a compound assignment' }
is $b<a>, 2, 'restored';

my $h = { a => 1 };
my $k = 'a';
{ temp $h{$k} = 9; is $h<a>, 9, 'a key in a variable' }
is $h<a>, 1, 'restored';
{ let $h<a> = 4; is $h<a>, 4, 'let'; Nil }
is $h<a>, 1, 'taken back by an unsuccessful block';
