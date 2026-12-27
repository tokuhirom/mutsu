use v6;
use Test;

# `[~~]` primes a `*` operand the way `~~` does.

plan 9;

is (* [~~] Int)(3), True, '* [~~] Int';
is (5 [~~] *)(5), True, '5 [~~] *';
is (5 [~~] *.succ), True, '5 [~~] *.succ calls the code';
is (5 ![~~] *.succ)(41), True, '5 ![~~] *.succ';
is (5 !~~ *.succ), False, '5 !~~ *.succ calls the code';
is (*.succ ![~~] Int)(1), False, '*.succ ![~~] Int';
is-deeply (1, 2, 'a').grep(* [~~] Int), (1, 2), 'as a matcher';
is (Int R~~ *)(5), True, 'Int R~~ *';
is (Int R~~ *.succ)(5), True, 'Int R~~ *.succ';
