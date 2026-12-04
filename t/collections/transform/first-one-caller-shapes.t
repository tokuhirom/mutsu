use Test;

# `.first` over the shapes the VM's former name-matching interceptor
# answered, now answered by the `Any.first` row alone (ADR-11276 §9.205).

plan 17;

my @a = 1, 5, 3, 8;
is @a.first, 1, 'no matcher';
is @a.first(* > 2), 5, 'a WhateverCode';
is @a.first({ $_ %% 4 }), 8, 'a block';
is @a.first(3), 3, 'a value smartmatches';
is @a.first(/5/), 5, 'a regex';
is-deeply @a.first(* > 100), Nil, 'no match is Nil';
is (1, 2, 3).Seq.first(* > 1), 2, 'a Seq';
is (1..*).first(* > 1000), 1001, 'an unbounded Range';
is ('a'..*).first(*.chars > 1), 'aa', 'an unbounded Str Range';

my %h = a => 1, b => 5;
is %h.first({ .value > 1 }).key, 'b', 'a Hash passes the Pair positionally';

@a.first(* == 5) = 50;
is-deeply @a, [1, 50, 3, 8], 'the answer is the Array element container';
@a.first({ $_ = 9 if $_ == 1; False });
is @a[0], 9, 'the matcher topic aliases the Array element';

class C is Array {}
my $c = C.new(4, 7, 9);
is $c.first(* > 5), 7, 'an Array subclass';

is-deeply [[1, 2], [3]].first(*.elems == 1), [3], 'an itemized element is matched whole';
is (1, 2, 3).map(* * 2).first(* > 2), 4, 'a map Seq';

sub early { (1, 2, 3).first({ return 42 if $_ == 2; False }) }
is early(), 42, 'return from the matcher leaves the enclosing sub';

my $count = 0;
(1..10).list.first({ $count++; $_ > 3 });
is $count, 4, 'the scan stops at the first match';
