use Test;

plan 24;

# `temp` and `let` of a block with phasers end with its body, before the
# phasers of its exit run (#25704).

my $x = 1;
my $seen;

{ LEAVE { $seen = $x }; temp $x = 9; }
is "$seen $x", '1 1', '`LEAVE` of a block';
{ ENTER { $seen = $x }; temp $x = 9; }
is "$seen $x", '1 1', '`ENTER`';
{ KEEP { $seen = "k$x" }; UNDO { $seen = "u$x" }; temp $x = 9; 1 }
is "$seen $x", 'k1 1', '`KEEP`';
{ KEEP { $seen = "k$x" }; UNDO { $seen = "u$x" }; let $x = 9; Nil }
is "$seen $x", 'u1 1', '`UNDO` and a `let` that fails';
{ KEEP { $seen = "k$x" }; UNDO { $seen = "u$x" }; let $x = 9; 1 }
is "$seen $x", 'k9 9', '`KEEP` and a `let` that holds';
$x = 1;
{ PRE { $seen = $x; 1 }; temp $x = 9; }
is "$seen $x", '1 1', '`PRE`';
{ POST { $seen = $x; 1 }; temp $x = 9; }
is "$seen $x", '1 1', '`POST`';
try { LEAVE { $seen = $x }; temp $x = 9; die }
is "$seen $x", '1 1', 'a block that dies';
{ LEAVE { $seen = $x }; let $x = 9; for 1..2 { } }
is "$seen $x", '1 1', 'a `let` of a block that ends in a loop';

if 1 { LEAVE { $seen = $x }; temp $x = 9; }
is "$seen $x", '1 1', 'a branch';
given 1 { LEAVE { $seen = $x }; temp $x = 9; }
is "$seen $x", '1 1', 'a `given`';
given 1 { when 1 { LEAVE { $seen = $x }; temp $x = 9; } }
is "$seen $x", '1 1', 'a `when`';

sub plain { LEAVE { $seen = $x }; temp $x = 9; }
plain;
is "$seen $x", '1 1', 'a sub';
sub returns { LEAVE { $seen = $x }; temp $x = 9; return 3 }
is returns(), 3, '... that returns';
is "$seen $x", '1 1', '... gives the variable back first';
sub nested { { LEAVE { $seen = $x }; temp $x = 9; return 4 } }
is nested(), 4, 'a `return` out of a block';
is "$seen $x", '1 1', '... gives it back too';
my &block = { LEAVE { $seen = $x }; temp $x = 9; };
block;
is "$seen $x", '1 1', 'a closure';

my @seen;
for 1..2 { LEAVE { @seen.push: $x }; temp $x = 9; }
is "@seen[] $x", '1 1 1', '`LEAVE` of a loop';
@seen = ();
for 1..2 { NEXT { @seen.push: $x }; temp $x = 9; }
is "@seen[] $x", '1 1 1', '`NEXT`';
@seen = ();
for 1..2 { LEAVE { @seen.push: $x }; temp $x = 9; next }
is "@seen[] $x", '1 1 1', '... and a `next`';

my @a = 1, 2;
{ LEAVE { $seen = "@a[]" }; temp @a[0] = 9; }
is "$seen|@a[]", '1 2|1 2', 'an element';
class A { has $.x is rw = 1 }
my $o = A.new;
{ LEAVE { $seen = $o.x }; temp $o.x = 9; }
is "$seen {$o.x}", '1 1', 'an attribute';

my \g = lazy gather { { LEAVE take "l"; temp $x = 9; take $x; take 2 }; take $x };
is g[^4], '9 2 l 1', 'a block of a lazy gather, left and entered again';
