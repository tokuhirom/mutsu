use v6;
use Test;

# A class that `is Hash` or `is Array` reads its keys and indices as the
# built-in one does.

plan 19;

role N { }
my $word = "a" but N;
my class HH is Hash { }
my $h = HH.new;
$h<a> = 4;
$h<7> = 1;
is $h{$word}, 4, 'a Str with a role mixed in';
ok $h{$word}:exists, ':exists';
$h{$word} = 5;
is $h<a>, 5, 'a store';
is $h{7}, 1, 'an Int key';
is $h{<7>}, 1, 'an allomorph key';
is $h{7.0}, 1, 'a Rat key';
ok $h{7}:exists, ':exists with an Int';
enum E <a B>;
is $h{a}, 5, 'an enum key';
$h{$word}:delete;
nok $h<a>:exists, ':delete';

my class HC is Hash { method AT-KEY($k) is rw { my $v := callsame; $v } }
$h = HC.new;
$h<a> = 4;
$h<7> = 1;
is $h{$word}, 4, 'callsame out of AT-KEY';
is $h{<7>}, 1, 'the same with an allomorph';

role S { method Str { "b" } }
my %plain = 7 => 1, a => 3, b => 2;
is %plain{7 but S}, 2, 'an Int is keyed by the Str of its role';
is %plain{"a" but S}, 3, 'a Str is the key as it is';

my $one = 1 but N;
my class AA is Array { }
my $x = AA.new(5, 6);
is $x[$one], 6, 'an Int with a role mixed in as an index';
ok $x[$one]:exists, ':exists of the index';
my class AC is Array { method AT-POS($i) { nextsame } }
$x = AC.new(5, 6);
is $x[$one], 6, 'nextsame out of AT-POS';
%plain{7 but S} = 5;
is %plain<b>, 5, 'a store under the Str of the role';
%plain{7 but S}:delete;
is-deeply %plain.keys.sort.List, <7 a>».Str.List, 'and a delete';
ok [5, 6].EXISTS-POS($one), 'Array.EXISTS-POS';
