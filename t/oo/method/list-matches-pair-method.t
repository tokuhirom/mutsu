use Test;

# `$list ~~ :method(value)` calls the method on the list, as on any other value.

plan 9;

ok [1, 2] ~~ :elems(2), 'an Array';
ok (1, 2) ~~ :elems(2), 'a List';
ok (1, 2).Seq ~~ :elems(2), 'a Seq';
ok (1, 2).Slip ~~ :elems(2), 'a Slip';
nok () ~~ :elems, 'an empty List has no elems';
ok (lazy 1..3) ~~ :is-lazy, 'a lazy list';
ok [1, 2] ~~ (elems => 2), 'a Pair written with =>';
ok %(a => 1) ~~ :a(1), 'a Hash still looks up its key';
dies-ok { (1, 2) ~~ :no-such-method }, 'an unknown method dies';
