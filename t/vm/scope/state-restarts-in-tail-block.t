use Test;

# A bare block is re-cloned every time its enclosing block runs, so its `state`
# variables start over, in the last statement of any kind of block, and they do
# not see a same-named `my` of a sibling block (#23095).

plan 13;

my @seen;
sub seen(&code, $times = 2) { @seen = (); code() for ^$times; @seen }

my &array = { { my @a = 1; }; { state @a = 5, 6; @seen.push: @a.elems } };
is-deeply seen(&array), [2, 2], 'an array beside a same-named `my`';
my &scalar = { { my $a = 1; }; { state $a = 5; @seen.push: $a++ } };
is-deeply seen(&scalar), [5, 5], 'a scalar beside one';
my &hash = { { my %a = :1x; }; { state %a = :2y; @seen.push: %a<y> } };
is-deeply seen(&hash), [2, 2], 'a hash beside one';
my &two = { { state $a = 5; @seen.push: ++$a; }; { state $a = 1; @seen.push: ++$a } };
is-deeply seen(&two), [6, 2, 6, 2], 'two `state` variables of one name';

my &sole = { { state $n = 0; @seen.push: ++$n } };
is-deeply seen(&sole), [1, 1], 'the only statement of a closure';
my &leave = { Nil; { state $n = 0; LEAVE { }; @seen.push: ++$n } };
is-deeply seen(&leave), [1, 1], 'a block with a phaser';
sub routine($x) { { state $n = 0; @seen.push: ++$n } }
is-deeply seen({ routine 1 }), [1, 1], 'the last statement of a routine';
sub by-when($_) { when 1 { { state $n = 0; @seen.push: ++$n } } }
is-deeply seen({ by-when 1 }), [1, 1], '... of a `when`';
sub by-given($x) { given $x { { state $n = 0; @seen.push: ++$n } } }
is-deeply seen({ by-given 1 }), [1, 1], '... of a `given`';
class C { method m { Nil; { state $n = 0; @seen.push: ++$n } } }
is-deeply seen({ C.m }), [1, 1], '... of a method';
is-deeply (1, 1).map({ Nil; { state $n = 0; ++$n } }).List, (1, 1), '... of a `.map` block';

my &own = { state $n = 0; @seen.push: ++$n };
is-deeply seen(&own), [1, 2], 'the state of the closure itself is kept';
@seen = ();
{ state $n = 0; @seen.push: ++$n } for ^2;
is-deeply @seen, [1, 2], 'and so is that of a loop body';
