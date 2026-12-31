use v6;
use Test;

# https://github.com/tokuhirom/mutsu/issues/25898
# `temp` and `let` on an element that is not there, and items of a List under a
# further subscript.

plan 27;

my $held;
my $p := Proxy.new(FETCH => method () { $held }, STORE => method (\x) { $held = x });

$held = (1, 2);
{ try { temp $p[5] = 4 } }
is-deeply $held, (1, 2), 'a refused temp does not lengthen a List behind a Proxy';
{ try { let $p[5] = 4 } }
is-deeply $held, (1, 2), '... nor does let';
my $list = (1, 2);
throws-like { temp $list[5] = 4 }, X::Assignment::RO, 'temp past a List is refused';
is-deeply $list, (1, 2), '... and leaves it alone';
{ temp $list[5] }
is-deeply $list, (1, 2), 'so does a temp without a value';

my @shaped[3] = 1, 2, 3;
throws-like { temp @shaped[5] = 4 }, Exception, 'temp past a shaped array is refused';
is @shaped.elems, 3, '... and keeps its shape';

$held = { :a(1) };
{ temp $p<zz> = 4; $p<zz>:delete }
is-deeply $held, { :a(1) }, 'a deleted element does not come back';
{ let $p<zz> = 4; $p<zz>:delete; Nil }
is-deeply $held, { :a(1) }, '... with let';
my %h = :a(1);
{ temp %h<zz> = 4; is %h<zz>, 4, 'temp creates an element' }
is-deeply %h, { :a(1), zz => Any }, '... which stays, undefined';
{ temp %h<new> = 4; %h = :b(2) }
is-deeply %h, { :b(2) }, 'a hash assigned as a whole keeps what it got';
{ temp %h<new> = 4; %h<new>:delete; %h<new> = 7 }
is %h<new>, 7, 'an element made anew keeps its value';
my %deep;
{ temp %deep<a><b> = 4; %deep<a><b>:delete }
is-deeply %deep, { a => {} }, 'an element of a hash that temp made';
my %object{Any};
{ temp %object{3} = 4; %object{3}:delete }
is %object.elems, 0, 'an element of an object hash';
my @a = 1, 2;
{ temp @a[4] = 4; @a = 7, 8 }
is-deeply @a, [7, 8], 'an array assigned as a whole keeps what it got';
{ temp @a[*+0] = 9; is @a[2], 9, 'temp on the element after the last' }
is @a.elems, 3, '... makes one element';
nok @a[2].defined, '... which is undone';
my @lazy = lazy 1..Inf;
{ temp @lazy[3] = 0; is @lazy[3], 0, 'temp on a lazy array' }
is @lazy[3], 4, '... which is undone';

$held = (1, 2);
my $pair = k => $p[1][0];
try $pair.value = 9;
is-deeply $held, (1, 2), 'a Pair does not write into a List behind a Proxy';
sub set($x is rw) { $x = 7 }
try set($p[1][0]);
is-deeply $held, (1, 2), '... nor does an `is rw` parameter';
my $bound := $p[1][0];
try $bound = 9;
is-deeply $held, (1, 2), '... nor a bound variable';
try set($list[1][0]);
is-deeply $list, (1, 2), 'the same without a Proxy';

my $v = 5;
my $holding = (1, $v, [2, 3]);
set($holding[1][0]);
is $v, 7, 'a variable in a List is written';
set($holding[2][0]);
is-deeply $holding[2], [7, 3], '... and so is an element of an Array in one';
