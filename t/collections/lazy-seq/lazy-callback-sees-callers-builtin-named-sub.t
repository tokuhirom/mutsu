use Test;
use lib 't/lib';
use LazyListReader;

plan 5;

# A lazy callback that another module pulls still calls its own unit's subs,
# also one named like a builtin.
sub words($w) { "U$w" }
sub mine($w)  { "M$w" }

is read-joined(<a b>.map({ words($_) })), 'Ua,Ub', 'a .map Seq';
is read-joined(<a b>.map({ words($_) }).list), 'Ua,Ub', 'its .list';
is read-joined(<a b>.map(-> $x { words($x) }).List), 'Ua,Ub', 'its .List, pointy block';
is read-joined(<a b>.grep({ words($_) eq 'Ua' }).list), 'a', 'a .grep';
is read-joined(<a b>.map({ mine($_) }).list), 'Ma,Mb', 'a sub with a name of its own';
