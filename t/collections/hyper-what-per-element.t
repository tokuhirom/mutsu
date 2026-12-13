use Test;

# `».WHAT` (and the other metaobject introspectors) hypers over the elements,
# as rakudo 2026.11 does, instead of answering the invocant's own type (#21487).

plan 6;

is-deeply (1, 2).Seq».WHAT, (Int, Int), '».WHAT over a Seq';
my %h = a => 1;
is-deeply %h.keys».WHAT, (Str,), '».WHAT over a Hash\'s keys';
is-deeply (1, 2)».WHAT, (Int, Int), '».WHAT over a List';
is-deeply [1, 'a']».WHAT, [Int, Str], '».WHAT over an Array keeps the Array';
is-deeply (1, Int)».DEFINITE, (True, False), '».DEFINITE per element';
is (1, 2).Seq».Str, '1 2', 'an ordinary method still hypers';
