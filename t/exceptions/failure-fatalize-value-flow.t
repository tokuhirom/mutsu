use Test;

# Under `try` and `use fatal`, rakudo throws a Failure only where FATALIZE
# sees it: a call result (operators included), a `try` block's tail, and a
# sunk value. A Failure that merely flows through a variable into an
# assignment, a list, a hash, an argument or a `return` stays a value
# (#19910). `use fatal` covers its whole block, the statements before it
# included. Every expected value was checked against rakudo.

plan 24;

sub mk { Failure.new("u") }
sub g($a) { 'g-ran' }
my $v;

# A Failure read from a variable is not thrown where it flows.
{ my $f = mk(); $v = try { my $x = $f; 1 }; is "{$v.^name} {$!.^name}", 'Int Nil', 'assignment from a variable'; }
{ my $f = mk(); $v = try { (1, $f, 3); 1 }; is "{$v.^name} {$!.^name}", 'Int Nil', 'a list element'; }
{ my $f = mk(); $v = try { [$f]; 1 }; is "{$v.^name} {$!.^name}", 'Int Nil', 'an array element'; }
{ my $f = mk(); $v = try { sink %(a => $f); 1 }; is "{$v.^name} {$!.^name}", 'Int Nil', 'a hash value'; }
{ my $f = mk(); $v = try { g($f) }; is "{$v.^name} {$!.^name}", 'Str Nil', 'a call argument'; }
{ my $f = mk(); sub k { use fatal; my $x = $f; 'k-ran' }; is k(), 'k-ran', 'assignment under use fatal'; }
{ my $f = mk(); sub k { use fatal; g($f) }; is k(), 'g-ran', 'an argument under use fatal'; }
{ my $f = mk(); sub z { try { return $f }; 'after' }; is z().^name, 'Failure', 'return from a try block'; }
{ my $f = mk(); sub z { { use fatal; return $f } }; is z().^name, 'Failure', 'return under use fatal'; }
{ my $g = mk(); my &c = (sub { use fatal; -> { $g } })(); is c().^name, 'Failure', 'a closure made under use fatal returning a variable'; }
{ my $g = mk(); my @r = (sub { use fatal; (1, 2).map({ $g }) })(); is @r[0].^name, 'Failure', 'a map block returning a variable'; }
{ my $g = mk(); sub k { use fatal; sink (1, $g); 'ran' }; is k(), 'ran', 'sinking a list that holds one'; }

# A try block's tail and a call result are thrown.
{ my $f = mk(); $v = try { $f }; is "{$v.^name} {$!.^name}", 'Any X::AdHoc', 'a try block ending in the variable'; }
{ my $f = mk(); $v = try { 1; $f }; is "{$v.^name} {$!.^name}", 'Any X::AdHoc', '...after another statement'; }
{ my $f = mk(); $v = try { sink $f; 1 }; is "{$v.^name} {$!.^name}", 'Any X::AdHoc', 'an explicit sink'; }
{ sub k { use fatal; my $x = +"a"; 'ran' }; $v = try k(); is "{$v.^name} {$!.^name}", 'Any X::Str::Numeric', 'a prefix operator is a call'; }
{ sub k { use fatal; my $x = 5 div 0; 'ran' }; $v = try k(); is "{$v.^name} {$!.^name}", 'Any X::Numeric::DivideByZero', 'an infix operator is a call'; }
{ sub k { use fatal; my @a = "a".map(*.Int); 'ran' }; $v = try k(); is "{$v.^name} {$!.^name}", 'Any X::Str::Numeric', 'a WhateverCode made under use fatal'; }

# use fatal covers its whole block.
{ sub s { my $f = mk(); use fatal; 7 }; throws-like { s() }, X::AdHoc, 'a call before use fatal in a sub'; }
{ my &c = { my $f = mk(); use fatal; 7 }; throws-like { c() }, X::AdHoc, '...in a closure'; }
{ sub s { my $f = mk(); { use fatal; Nil; LEAVE {} }; 7 }; is s(), 7, 'a nested block\'s use fatal is its own'; }
{ class K { method m { my $x = "a".Int; use fatal; 1 } }; throws-like { K.m }, X::Str::Numeric, 'a method body'; }

# The statement form `try STMT` does not fatalize, a modifier included.
{ my @x; try (push @x, .abs with 12 div $_) for 0..4; is @x, (12, 6, 4, 3), 'try STMT for LIST'; }
{ my @x; try push @x, .abs with 12 div $_ for 0..4; is @x, (12, 6, 4, 3), '...without parentheses'; }
