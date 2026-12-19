use Test;

# A `.map` whose callback literal is a fresh closure on every iteration of an
# enclosing loop: the per-code memos (the native rw map's body
# classification) must answer for each block on its own.

plan 7;

my @a = 1, 2, 3;
my @which;
@which.push: @a.map(*.WHICH).join(' ') for ^20;
is @which[19], 'Int|1 Int|2 Int|3', 'a WhateverCode literal in a loop maps every time';

my @b = 1, 2, 3;
for ^5 { @b.map({ $_++ }).eager }
is @b, [6, 7, 8], 'a topic-writing block literal in a loop writes back every time';

my @c = 1, 2, 3;
my @sums;
for ^5 {
    @sums.push: @c.map({ $_ * 2 }).sum;
    @c.map({ $_ += 1 }).eager;
}
is @sums, [12, 18, 24, 30, 36], 'a read-only and a writing block alternate in one loop';
is @c, [6, 7, 8], 'only the writing block changes the source';

my @objs = 1, 'a', 2.5;
my @kinds;
@kinds.push: @objs.map(*.WHICH.^name).join(',') for ^10;
is @kinds[9], 'ValueObjAt,ValueObjAt,ValueObjAt', 'WHICH of value types is a ValueObjAt';

class P { }
my $p = P.new;
is $p.WHICH.^name, 'ObjAt', 'WHICH of an object is an ObjAt';
is (1, 2).map(*.WHICH).join(' '), 'Int|1 Int|2', 'a List receiver joins the same way';
