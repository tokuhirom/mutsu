use Test;
use lib 't/lib';
use MethodReadsFileLexical;

# A method's repeated reads of its module's file-scope `my` resolve the same
# cell for the rest of the call (#18274). A rebind or assignment made by
# another routine in the middle of the call is still seen by the next read.

plan 5;

my $o = MethodReadsFileLexical.new;
is-deeply $o.assigning-loop, [1, 1, 101, 101], 'an assignment by a callee is seen by later reads';
is-deeply $o.rebinding-loop, [101, 101, 111, 111], 'a rebind by a callee is seen by later reads';
is $o.constant-loop, 35, 'a file-scope constant read in a loop';
is-deeply $o.recurse(2), [111, [111, 111, 111], 111], 'a recursive call reads the same cell';
$o.reset;
is-deeply $o.assigning-loop, [1, 1, 101, 101], 'reads follow a reset made by another method';
