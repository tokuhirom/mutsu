use Test;
use NativeCall;

# A built-in Array or List matched against a class the program or a module
# registered: False, unless something in the protocol answers first.

plan 21;

class Plain { }
class Picky { method ACCEPTS($x) { True } }
class Derived is Picky { }
class MyArr is Array { }
class MyList is List { }
role R { }
subset Short of List where *.elems < 3;

my @a = 1e0, 2e0, 3e0;
my $l = (1, 2);
my @cases;
for ^3 {
    @cases.push: (@a ~~ Plain), (@a ~~ Plain:D), ($l ~~ Plain), (@a !~~ Plain);
}
is-deeply @cases[^4], (False, False, False, True), 'user class: no match, three times over';
is-deeply @cases[8..11], (False, False, False, True), 'answers stay the same on repeats';

ok (@a ~~ Picky), 'a class ACCEPTS answers';
ok (@a ~~ Derived), 'an inherited ACCEPTS answers';

my $ma = MyArr.new(1, 2);
ok ($ma ~~ MyArr), 'an Array subclass instance matches its class';
ok ($ma ~~ Array), 'and Array';
nok (@a ~~ MyArr), 'a plain Array is not an Array subclass';
ok (MyList.new(1) ~~ MyList), 'a List subclass instance matches its class';

nok (@a ~~ CArray), 'Array is not a CArray';
nok (@a ~~ CArray[num64]), 'Array is not a CArray[num64]';
nok (@a ~~ CArray:D), 'Array is not a CArray:D';
ok (CArray[num64].new ~~ CArray[num64]), 'a CArray[num64] still matches';

ok (@a ~~ Positional:D), 'roles still answer';
ok ($l ~~ Short), 'subsets still answer';
ok ((@a but R) ~~ R), 'a list with a mixed-in role answers through the role';

my @typed of Int = 1, 2;
nok (@typed ~~ Plain), 'a typed Array is not a user class';
ok (@typed ~~ Array[Int]), 'a typed Array still matches its parameterized type';

my $got = (^4).map({ @a ~~ CArray[num64] || @a ~~ Plain }).List;
is-deeply $got, (False, False, False, False), 'inside a loop body';

# The verdict is remembered for the type judged last: alternating types
# must not reuse each other's answer.
my $alt = (^6).map({ $_ %% 2 ?? (@a ~~ Plain) !! (@a ~~ Picky) }).List;
is-deeply $alt, (False, True, False, True, False, True), 'alternating type objects';
my $par = (^4).map({ $_ %% 2 ?? (@a ~~ CArray[num64]) !! (@a ~~ CArray[num32]) }).List;
is-deeply $par, (False, False, False, False), 'alternating parameterizations';

use nqp;
my $buf := IterationBuffer.new;
$buf.push(1);
ok $buf ~~ IterationBuffer, 'an IterationBuffer is an instance of its class';
