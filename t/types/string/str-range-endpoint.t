use Test;

plan 18;

is (^"3").raku, '^3', 'prefix range numifies a literal string';
is (0..^"3").raku, '^3', 'a numeric start numifies the string endpoint';
is (1.."3").raku, '1..3', 'an inclusive range also numifies the string endpoint';
is (1^.."3").raku, '1^..3', 'an exclusive start numifies the string endpoint';
is (1^..^"3").raku, '1^..^3', 'two exclusive bounds numify the string endpoint';
is (^"3.5").raku, '0..^3.5', 'a fractional string keeps its precision';
is (1..^"3.5").raku, '1..^3.5', 'a fractional exclusive endpoint keeps its precision';
is ("0"..^"3").raku, '"0"..^"3"', 'a string range keeps its string endpoints';
is ("0"..^3).raku, '"0"..^3', 'a numeric end keeps a string start';
is (&prefix:<^>("3")).raku, '^3', 'the routine form numifies the endpoint';
is ((1, 2) Z..^ ("3", "4"))[0].raku, '1..^3', 'a range metaoperator numifies the endpoint';

my @numbers = 1, 2 ... *;
is-deeply @numbers[^"3"].List, (1, 2, 3), 'literal string prefix slices a lazy array';
is-deeply @numbers[0..^"3"].List, (1, 2, 3), 'literal string endpoint bounds a lazy slice';
my $limit;
is-deeply @numbers[^($limit // "3")].List, (1, 2, 3), 'a computed string also bounds the slice';

throws-like { ^"bad" }, X::Str::Numeric, 'a non-numeric prefix endpoint is rejected';
throws-like { 0..^"bad" }, X::Str::Numeric, 'a non-numeric endpoint after a number is rejected';
throws-like { ^"3+0i" }, X::Range::InvalidArg, 'prefix rejects a numerified Complex endpoint';
is (0..^"3+0i").raku, '0..^3e0', 'the infix operator coerces a complex string to Real';
