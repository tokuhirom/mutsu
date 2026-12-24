use v6.d;
use Test;

# A child class that declares an attribute its parent has: two attributes, one
# per class (#23519).
plan 12;

class A { has $.w is rw = 1; method a-read { $!w }; method a-set($v) { $!w = $v } }
class B is A { has $.w is rw = 2; method b-read { $!w }; method b-set($v) { $!w = $v; self.w } }

my $b = B.new;
is $b.w, 2, 'the accessor reads the attribute of the child';
is $b.b-read, 2, '`$!w` in the child';
is $b.a-read, 1, '`$!w` in the parent';
is $b.b-set(4), 4, 'the accessor sees a store through `$!w`';
is $b.a-read, 1, 'which leaves the attribute of the parent alone';
$b.w = 7;
is $b.b-read, 7, '`$!w` sees a store through the accessor';
$b.A::w = 5;
is $b.a-read, 5, 'a qualified store reaches the attribute of the parent';
is $b.A::w, 5, 'and the qualified read answers it';
is $b.w, 7, 'the attribute of the child is untouched';
$b.a-set(6);
is $b.A::w, 6, 'the qualified read sees a store in a method of the parent';

class C { has $.u; has Int $.i; method u-of-c { $!u }; method i-of-c { $!i } }
class D is C { has $.u; has Int $.i }
is-deeply D.new.u-of-c, Any, 'an unset attribute of the parent is Any';
is-deeply D.new.i-of-c, Int, 'or its type object';
