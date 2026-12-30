use Test;

plan 26;

# `my @b := @a` and `my %g := %h`: both names are one container, whichever of
# them a change goes through, on every call.
sub message(&code) { try code(); $! ?? $!.message !! 'lived' }

sub element(@p) { my @b := @p; @b[0] }
is (^300).map({ element([$_, 1]) }).sum, 44850, 'the alias reads the array';

sub same(@p) { my @b := @p; @b =:= @p }
is (^300).grep({ same([1]) }).elems, 300, 'and is the same container';

sub pushes(@p) { my @b := @p; @b.push(9); @p.push(8); @b.elems ~ @p.elems }
is (^300).map({ pushes([1]) }).unique.join('|'), '33', 'a push shows through both';

sub assigns(@p) { my @b := @p; @b = 7, 8, 9; @p.join(',') }
is (^300).map({ assigns([1]) }).unique.join('|'), '7,8,9', 'so does an assignment to the alias';

sub assigns-source(@p) { my @b := @p; @p = 7, 8; @b.join(',') }
is (^300).map({ assigns-source([1]) }).unique.join('|'), '7,8', 'and one to the array';

my @caller;
sub to-caller(@p) { my @b := @p; @b[1] = 5; @b = |@b, 6 }
for ^300 { @caller = 1, 2; to-caller(@caller) }
is @caller.join(','), '1,5,6', 'the array of the caller changes too';

sub stores(@p) { my @b := @p; @b[3] = 4; @p.elems ~ @p[3] }
is (^300).map({ stores([1]) }).unique.join('|'), '44', 'an element store';

sub three(@p) { my @b := @p; my @c := @b; @c.push(2); @p.elems ~ @b.elems ~ @c.elems }
is (^300).map({ three([1]) }).unique.join('|'), '222', 'an alias of the alias';

sub rebinds(@p) { my @b := @p; my @d = 5, 6; @b := @d; @b.push(7); @p.join(',') ~ '/' ~ @d.join(',') }
is (^300).map({ rebinds([1]) }).unique.join('|'), '1/5,6,7', 'the alias can be bound again';

sub rebinds-source(@p is copy) { my @b := @p; my @d = 5, 6; @p := @d; @b.push(7); @b.join(',') ~ '/' ~ @d.join(',') }
is (^300).map({ rebinds-source([1]) }).unique.join('|'), '1,7/5,6', 'and so can the array';

sub own() { my @a = 1, 2; my @b := @a; @b.push(3); my @c = @b; @c.push(4); @a.elems ~ @c.elems }
is (^300).map({ own() }).unique.join('|'), '34', 'two variables of the sub; a copy stays a copy';

sub in-loop() { my @r; for ^20 -> $i { my @a = $i; my @b := @a; @b.push($i + 1); @r.push(@a.sum) }; @r.join(',') }
is (^20).map({ in-loop() }).unique.join('|'), (^20).map(* * 2 + 1).join(','), 'a new pair on every turn of a loop';

sub kept() { my @r; for ^5 -> $i { my @a = $i; my @b := @a; @r.push(@b) }; @r.map(*.join).join(',') }
is (^50).map({ kept() }).unique.join('|'), '0,1,2,3,4', 'the arrays of earlier turns stay';

sub captured(@p) { my @b := @p; my &f = { @b.push(2) }; f(); @p.elems }
is (^300).map({ captured([1]) }).unique.join('|'), '2', 'a closure changes the alias';

sub list-parameter(@p) { my @b := @p; message({ @b.push(1) }) }
ok (^300).map({ list-parameter((1, 2)) }).unique[0].contains('immutable'), 'a List stays immutable';

sub typed(Int @p) { my @b := @p; @b.of.^name ~ message({ @b.push('x') }).contains('Int') }
is (^50).map({ my Int @i = 1, 2; typed(@i) }).unique.join('|'), 'IntTrue', 'a typed array stays typed';

sub with-default() { my @a is default(5); my @b := @a; @b[2] = 1; ~@b[0] ~ @a[0] }
is (^50).map({ with-default() }).unique.join('|'), '55', 'the default goes with the array';

sub key(%p) { my %g := %p; %g<a> }
is (^300).map({ key(%(a => $_)) }).sum, 44850, 'a hash is read';

sub key-stores(%p) { my %g := %p; %g<b> = 2; %p<c> = 3; %g.keys.sort.join ~ %p.elems }
is (^300).map({ key-stores(%(a => 1)) }).unique.join('|'), 'abc3', 'and changed through both names';

sub hash-assigns(%p) { my %g := %p; %g = x => 1; %p.keys.join }
is (^300).map({ hash-assigns(%(a => 1)) }).unique.join('|'), 'x', 'and assigned';

sub hash-deletes(%p) { my %g := %p; %g<a>:delete; %p.elems }
is (^300).map({ hash-deletes(%(a => 1, b => 2)) }).unique.join('|'), '1', 'and deleted from';

sub object-hash() { my %h{Int}; my %g := %h; %g{3} = 1; %h.keys[0].^name }
is (^50).map({ object-hash() }).unique.join('|'), 'Int', 'an object hash keeps its keys';

sub evaluated(@p) { my @b := @p; EVAL '@b.push(5); @p.elems' }
is evaluated([1]), 2, 'EVAL finds both names';

sub inner() { my @p = 1, 2; my @b := @p; @b.push(3); @p.elems }
sub outer(@p) { my @b := @p; inner() ~ @b.elems ~ @p.elems }
is (^300).map({ outer([1]) }).unique.join('|'), '311', 'a callee with the same names has its own';

sub recursive(@p, $n) { my @b := @p; @b.push($n); recursive(@b, $n - 1) if $n; @p.elems }
is recursive([], 50), 51, 'recursion';

class C { method m(@p) { my @b := @p; @b.push(1); @p.elems }; has @.l; method own() { my @b := @!l; @b.push(1); @!l.elems } }
is (^300).map({ C.m([1]) }).unique.join('|') ~ C.new.own, '21', 'a parameter and an attribute of a method';
