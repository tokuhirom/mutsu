use v6;
use Test;

# `temp` / `let` on an element reached through `self`, a call or an accessor,
# and on an element of an `is Hash` / `is Array` object (#24528).

plan 16;

class H is Hash {
    method in-method { temp self<L> = 3; my $seen = +self<L>; $seen }
    method in-block  { { temp self<L> = 3; }; +self<L> }
    method bare      { { temp self<L>; self<L> = 3 }; +self<L> }
    method add       { my $seen; { temp self<L> += 3; $seen = +self<L> }; $seen }
}
my $h = H.new;
$h<L> = 1;
is $h.in-method, 3, 'temp self<L> = 3 is seen in the method';
is $h<L>, 1, '... and undone after it';
is $h.in-block, 1, 'temp self<L> = 3 in a block is undone after the block';
is $h.bare, 1, 'so is a store after a bare temp self<L>';
is $h.add, 4, 'temp self<L> += 3 starts from the old value';
is $h<L>, 1, '... and is undone';
{ temp $h<L> = 3; }
is $h<L>, 1, 'temp on an element of an is Hash object';

class A is Array { method m { temp self[0] = 3; +self[0] } }
my $a = A.new(1, 2);
is $a.m, 3, 'temp self[0] = 3 is seen in the method';
is $a[0], 1, '... and undone after it';
{ temp $a[1] = 9; }
is $a[1], 2, 'temp on an element of an is Array object';

my %data = a => 1, b => { c => 2 };
sub data { %data }
{ temp data()<a> = 5; is %data<a>, 5, 'temp on an element of what a sub returns'; }
is %data<a>, 1, '... is undone';

class P { has %.h; method m { { temp %.h<a> = 5; }; %!h<a> } }
my $p = P.new(h => { a => 1, b => { c => 2 } });
is $p.m, 1, 'temp %.h<a> is undone';
{ temp $p.h<b><c> = 5; is $p.h<b><c>, 5, 'temp on a nested element behind an accessor'; }
is $p.h<b><c>, 2, '... is undone';

my @l = 1, { k => 2 };
{ let @l[1]<k> = 3; Nil }
is @l[1]<k>, 2, 'let on a nested element is undone by a block that fails';
