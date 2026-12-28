use Test;

# A routine called by its package-qualified name, without parentheses, takes a
# statement prefix that begins a term (`supply { }`, `try { }`, an anonymous
# `sub`, ...) or a pointy block as its first argument, and the rest of the
# list after it. Every case is written out as its own statement, in the
# positions a call can stand in.

module M {
    our $seen = '';
    our sub f(|c) { $seen = c.list.elems ~ '/' ~ c.hash.keys.sort.join(','); 'r' }
    our sub items() { 1, 2 }
    our sub five() { 5 }
}
module Outer::Inner {
    our sub g(|c) { c.list.elems ~ '/' ~ c.hash.keys.sort.join(',') }
}
sub ignore(|) { }
sub do-it() { 7 }

plan 65;

my $r;
my @l;

$M::seen = '';
M::f supply { emit 1 }, x => 2;
is $M::seen, '1/x', 'supply as a statement';

$M::seen = '';
$r = M::f supply { emit 1 }, x => 2;
is $M::seen, '1/x', 'supply assigned';

$M::seen = '';
ignore M::f supply { emit 1 }, x => 2;
is $M::seen, '1/x', 'supply in the arguments of another call';

$M::seen = '';
(M::f supply { emit 1 }, x => 2);
is $M::seen, '1/x', 'supply in parentheses';

$M::seen = '';
@l = 7, M::f supply { emit 1 }, x => 2;
is $M::seen, '1/x', 'supply after another list element';

$M::seen = '';
M::f react { }, x => 2;
is $M::seen, '1/x', 'react as a statement';

$M::seen = '';
$r = M::f react { }, x => 2;
is $M::seen, '1/x', 'react assigned';

$M::seen = '';
ignore M::f react { }, x => 2;
is $M::seen, '1/x', 'react in the arguments of another call';

$M::seen = '';
(M::f react { }, x => 2);
is $M::seen, '1/x', 'react in parentheses';

$M::seen = '';
@l = 7, M::f react { }, x => 2;
is $M::seen, '1/x', 'react after another list element';

$M::seen = '';
M::f start { 1 }, x => 2;
is $M::seen, '1/x', 'start as a statement';

$M::seen = '';
$r = M::f start { 1 }, x => 2;
is $M::seen, '1/x', 'start assigned';

$M::seen = '';
ignore M::f start { 1 }, x => 2;
is $M::seen, '1/x', 'start in the arguments of another call';

$M::seen = '';
(M::f start { 1 }, x => 2);
is $M::seen, '1/x', 'start in parentheses';

$M::seen = '';
@l = 7, M::f start { 1 }, x => 2;
is $M::seen, '1/x', 'start after another list element';

$M::seen = '';
M::f gather { take 1 }, x => 2;
is $M::seen, '1/x', 'gather as a statement';

$M::seen = '';
$r = M::f gather { take 1 }, x => 2;
is $M::seen, '1/x', 'gather assigned';

$M::seen = '';
ignore M::f gather { take 1 }, x => 2;
is $M::seen, '1/x', 'gather in the arguments of another call';

$M::seen = '';
(M::f gather { take 1 }, x => 2);
is $M::seen, '1/x', 'gather in parentheses';

$M::seen = '';
@l = 7, M::f gather { take 1 }, x => 2;
is $M::seen, '1/x', 'gather after another list element';

$M::seen = '';
M::f do { 1 }, x => 2;
is $M::seen, '1/x', 'do as a statement';

$M::seen = '';
$r = M::f do { 1 }, x => 2;
is $M::seen, '1/x', 'do assigned';

$M::seen = '';
ignore M::f do { 1 }, x => 2;
is $M::seen, '1/x', 'do in the arguments of another call';

$M::seen = '';
(M::f do { 1 }, x => 2);
is $M::seen, '1/x', 'do in parentheses';

$M::seen = '';
@l = 7, M::f do { 1 }, x => 2;
is $M::seen, '1/x', 'do after another list element';

$M::seen = '';
M::f try { 1 }, x => 2;
is $M::seen, '1/x', 'try as a statement';

$M::seen = '';
$r = M::f try { 1 }, x => 2;
is $M::seen, '1/x', 'try assigned';

$M::seen = '';
ignore M::f try { 1 }, x => 2;
is $M::seen, '1/x', 'try in the arguments of another call';

$M::seen = '';
(M::f try { 1 }, x => 2);
is $M::seen, '1/x', 'try in parentheses';

$M::seen = '';
@l = 7, M::f try { 1 }, x => 2;
is $M::seen, '1/x', 'try after another list element';

$M::seen = '';
M::f quietly { 1 }, x => 2;
is $M::seen, '1/x', 'quietly as a statement';

$M::seen = '';
$r = M::f quietly { 1 }, x => 2;
is $M::seen, '1/x', 'quietly assigned';

$M::seen = '';
ignore M::f quietly { 1 }, x => 2;
is $M::seen, '1/x', 'quietly in the arguments of another call';

$M::seen = '';
(M::f quietly { 1 }, x => 2);
is $M::seen, '1/x', 'quietly in parentheses';

$M::seen = '';
@l = 7, M::f quietly { 1 }, x => 2;
is $M::seen, '1/x', 'quietly after another list element';

$M::seen = '';
M::f sink { 1 }, x => 2;
is $M::seen, '1/x', 'sink as a statement';

$M::seen = '';
$r = M::f sink { 1 }, x => 2;
is $M::seen, '1/x', 'sink assigned';

$M::seen = '';
ignore M::f sink { 1 }, x => 2;
is $M::seen, '1/x', 'sink in the arguments of another call';

$M::seen = '';
(M::f sink { 1 }, x => 2);
is $M::seen, '1/x', 'sink in parentheses';

$M::seen = '';
@l = 7, M::f sink { 1 }, x => 2;
is $M::seen, '1/x', 'sink after another list element';

$M::seen = '';
M::f sub { 1 }, x => 2;
is $M::seen, '1/x', 'sub as a statement';

$M::seen = '';
$r = M::f sub { 1 }, x => 2;
is $M::seen, '1/x', 'sub assigned';

$M::seen = '';
ignore M::f sub { 1 }, x => 2;
is $M::seen, '1/x', 'sub in the arguments of another call';

$M::seen = '';
(M::f sub { 1 }, x => 2);
is $M::seen, '1/x', 'sub in parentheses';

$M::seen = '';
@l = 7, M::f sub { 1 }, x => 2;
is $M::seen, '1/x', 'sub after another list element';

$M::seen = '';
M::f sub ($a) { $a }, x => 2;
is $M::seen, '1/x', 'sub with a signature as a statement';

$M::seen = '';
$r = M::f sub ($a) { $a }, x => 2;
is $M::seen, '1/x', 'sub with a signature assigned';

$M::seen = '';
ignore M::f sub ($a) { $a }, x => 2;
is $M::seen, '1/x', 'sub with a signature in the arguments of another call';

$M::seen = '';
(M::f sub ($a) { $a }, x => 2);
is $M::seen, '1/x', 'sub with a signature in parentheses';

$M::seen = '';
@l = 7, M::f sub ($a) { $a }, x => 2;
is $M::seen, '1/x', 'sub with a signature after another list element';

# The shape that started this: a block over several lines, then named arguments.
$M::seen = '';
M::f supply {
    whenever Supply.from-list(1) { }
}, state => 1, body => -> %s { 2 };
is $M::seen, '1/body,state', 'a supply block over several lines, then named arguments';

is (Outer::Inner::g supply { emit 1 }, 2), '2/', 'a routine in a nested package';
is (Outer::Inner::g try { 1 }, x => 2), '1/x', 'a routine in a nested package, with a named argument';

# A word that only starts like a prefix, or that is a pair's key, is not one.
$M::seen = '';
M::f do-it(), 2;
is $M::seen, '2/', 'a call of a routine whose name starts with "do" is an ordinary argument';
$M::seen = '';
M::f do => 1;
is $M::seen, '0/do', 'do => 1 is a named argument';
$M::seen = '';
M::f try => 1, 2;
is $M::seen, '1/try', 'try => 1 is a named argument';

# Pointy blocks.
$M::seen = '';
M::f -> $x { 1 }, 2;
is $M::seen, '2/', 'a pointy block as a statement';
$M::seen = '';
$r = M::f <-> $x { 1 }, y => 2;
is $M::seen, '1/y', 'a rw pointy block, assigned';
$M::seen = '';
(M::f -> $x { 1 }, 2);
is $M::seen, '2/', 'a pointy block in parentheses';
$M::seen = '';
ignore M::f -> $x { 1 }, 2;
is $M::seen, '2/', 'a pointy block in the arguments of another call';
$M::seen = '';
@l = 7, M::f -> $x { 1 }, 2;
is $M::seen, '2/', 'a pointy block after another list element';

# A control statement's header keeps its block.
my @got;
for M::items() -> $x { @got.push: $x }
is @got, [1, 2], 'for keeps its pointy block after a qualified call';
my $w;
with M::five() -> $v { $w = $v }
is $w, 5, 'with keeps its pointy block after a qualified call';
if M::five() -> $v { $w = $v + 1 }
is $w, 6, 'if keeps its pointy block after a qualified call';
is (M::five() + 1), 6, 'a qualified call with parentheses is still followed by an infix';
