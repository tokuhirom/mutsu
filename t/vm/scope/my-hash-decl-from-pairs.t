use Test;

# `my %h = <pairs>` in a routine takes the declaration lane
# (vm_decl_hash_lane.rs); every shape it admits must store what the general
# store stores, and every shape it declines must keep working.

plan 21;

sub one($k, $v) { my %h = $k => $v; %h }
is-deeply one('a', 1), %(a => 1), 'a computed-key Pair';
my $v = 5;
sub copy-of { my %h = x => $v; %h }
my %c = copy-of(); $v = 6;
is %c<x>, 5, 'the value is copied, not bound';

sub many { my %h = (a => 1, b => 2, a => 3); %h }
is-deeply many(), %(a => 3, b => 2), 'a list of Pairs, the last duplicate wins';

sub with-nil { my %h = a => Nil; %h }
is with-nil().raku, '{:a(Any)}', 'a Nil value decays to Any (declined)';

sub holds-array { my @l = 1, 2; my %h = k => @l; @l.push: 3; %h<k> }
is-deeply holds-array(), [1, 2, 3], 'an Array value is the same Array';

sub fresh-each(@seen) {
    for ^3 { my %h = n => $_; %h<m> = 1; @seen.push: %h.elems }
}
my @seen; fresh-each(@seen);
is-deeply @seen, [2, 2, 2], 'each iteration gets a fresh hash';

sub named { my %h = k => 1; %h.VAR.name }
is named(), '%h', 'the container is named after the variable';

sub int-key { my %h = (1 => 'one'); %h.keys[0].WHAT }
is int-key(), Str, 'a Pair literal key is a Str';

sub allo { my $k = <7>; my %h = $k => 1; %h.keys[0].WHAT }
is allo(), Str, 'an allomorph key stores its Str (declined)';

sub flat-list { my %h = 1, 2, 3, 4; %h }
is-deeply flat-list(), %('1' => 2, '3' => 4), 'a flat list (declined)';

sub empty { my %h = (); %h }
is-deeply empty(), %(), 'an empty list';

sub with-default { my %h is default(0) = a => 1; %h<zz> }
is with-default(), 0, 'is default (declined)';

sub typed { my Int %h = a => 1; %h.WHAT }
is typed().raku, 'Hash[Int]', 'a typed hash (declined)';

sub object-hash { my %h{Int} = 1 => 2; %h.keys[0].WHAT }
is object-hash(), Int, 'an object hash (declined)';

class C { method m($k) { my %children = $k => self; %children } }
is-deeply C.new.m('z').keys.List, ('z',), 'in a method';

sub push-after($k) { my %h = $k => [1]; %h{$k}.push(2); %h }
is-deeply push-after('a'), %(a => [1, 2]), 'a later push into a value';
is-deeply push-after('a'), %(a => [1, 2]), 'and a second call starts fresh';

sub closure-reads { my %h = k => 1; my &f = { %h<k> }; %h<k> = 2; f() }
is closure-reads(), 2, 'a closure sees the declared hash';

# A pair made of an `is copy` scalar holds the variable's container.
sub from-copies(:@point is copy, :$j is copy) {
    my %h = :@point, :$j;
    $j = 9;
    %h<j> = %h<j> * 2;
    ($j, %h)
}
is-deeply from-copies(point => [1, 2], j => 4), (9, %(point => [1, 2], j => 8)),
    'an is copy scalar in a colonpair is copied, not bound';
sub from-copy-lists($l is copy) { my %h = :$l; $l = 3; %h }
is-deeply from-copy-lists([1, 2]), %(l => [1, 2]), 'one holding an Array';
sub from-nil($n is copy) { $n = Nil; my %h = :$n, a => 1; %h.elems }
is from-nil(3), 2, 'one reset to its default';
