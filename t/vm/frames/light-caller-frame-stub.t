use Test;

# With `Test` loaded and no deep by-name caller reader in the file, a light
# call records the frame it is made from as a stub, not a full caller-frame
# entry (ADR-7565). `callframe(N)` rebuilds each stub: depth, code and the
# calling frame's lexicals must read as a full entry's would, and a light
# call left by an exception must drop its stub.

plan 8;

sub peek-name(Int $n) { callframe($n).code.name }

sub n3($a) { peek-name(1) ~ ',' ~ peek-name(2) ~ ',' ~ peek-name(3) }
sub n2($a) { n3($a) }
sub n1($a) { n2($a) }
is n1(1), 'n3,n2,n1', 'three consecutive light frames, each at its own depth';

class C { method m($s) { n2($s) } }
is C.new.m(1), 'n3,n2,m', 'a full method call below light frames';

sub thrower($a) { die 'boom' }
sub catcher($a) { try thrower($a); peek-name(1) }
is catcher(1), 'catcher', 'a light call left by an exception drops its stub';
is n1(1), 'n3,n2,n1', 'and later walks still count frames right';

sub rec(Int $n) { $n ?? rec($n - 1) !! peek-name(3) }
is rec(5), 'rec', 'recursive light frames';

sub inner() { callframe(2).my<$v> }
sub middle($a) { inner() }
my $v = 42;
my &keep = { $v };
is middle(1), 42, 'callframe(2).my sees the lexicals of the frame a light call was made from';
$v = 7;
is middle(2), 7, 'and their latest values';

my $sum = 0;
sub hot(Int $i) { $i * 2 }
$sum += hot($_) for ^100;
is $sum, 9900, 'a hot loop of light calls computes the same';
