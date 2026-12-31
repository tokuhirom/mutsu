use Test;

# Integer division and `=~=` on text that is no number (#24311).

plan 20;

throws-like { ("a" mod "b").sink }, X::Str::Numeric, 'mod, both';
throws-like { ("a" mod 2).sink }, X::Str::Numeric, 'mod, the left';
throws-like { (5 mod "a").sink }, X::Str::Numeric, 'mod, the right';
is "7" mod "4", 3, 'mod on numeric text';
dies-ok { ("a" div 2).sink }, 'div, the left';
throws-like { (5 div "a").sink }, X::Numeric::DivideByZero, 'div, the right';
throws-like { "a" =~= "b" }, X::Str::Numeric, '=~=, both';
throws-like { "a" =~= 1 }, X::Str::Numeric, '=~=, the left';
ok 1 =~= "1", '=~= on numeric text';

# `$a mod $b` is `$a - ($a div $b) * $b`, and `div` takes both as Ints (#25853).
throws-like { (0.1e0 mod "0.1").sink }, X::Numeric::DivideByZero, 'text below 1 divides by zero';
throws-like { (7.9 mod 0.5).sink }, X::Numeric::DivideByZero, 'a Rat below 1 too';
is-deeply "7.9" mod "2.9", -0.8, 'two texts';
is-deeply 7.9 mod 2.9, -0.8, 'two Rats';
is-deeply 7.9 mod "-2.9", -3.7, 'a negative text';
is-deeply "-7.9" mod 7, -0.9, 'a negative left side';
is-deeply "7" mod "2e0", 1e0, 'text of a Num';
is-deeply 5.5e0 mod 2, 1.5e0, 'a Num and an Int';
is 7.9 % 2.9, 2.1, '% keeps the floored remainder';
is-deeply Duration.new(7.9) mod 2.9e0, Duration.new(-0.8), 'a Duration';
throws-like { (Duration.new(7.9) mod 0.5).sink }, X::Numeric::DivideByZero, '... below 1';
