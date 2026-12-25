use Test;

# Integer division and `=~=` on text that is no number (#24311).

plan 9;

throws-like { ("a" mod "b").sink }, X::Str::Numeric, 'mod, both';
throws-like { ("a" mod 2).sink }, X::Str::Numeric, 'mod, the left';
throws-like { (5 mod "a").sink }, X::Str::Numeric, 'mod, the right';
is "7" mod "4", 3, 'mod on numeric text';
dies-ok { ("a" div 2).sink }, 'div, the left';
throws-like { (5 div "a").sink }, X::Numeric::DivideByZero, 'div, the right';
throws-like { "a" =~= "b" }, X::Str::Numeric, '=~=, both';
throws-like { "a" =~= 1 }, X::Str::Numeric, '=~=, the left';
ok 1 =~= "1", '=~= on numeric text';
