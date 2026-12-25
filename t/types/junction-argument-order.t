use Test;

# A call threads over its positional Junctions before its named ones (#23705).

plan 9;

sub f($a, :$b) { "$a$b" }
is f(any(1, 2), :b(all(3, 4))).raku, 'any(all("13", "14"), all("23", "24"))',
    'a positional any before a named all';
is f(:b(all(3, 4)), any(1, 2)).raku, 'any(all("13", "14"), all("23", "24"))',
    'the order in the call does not matter';
is f(1, :b(all(3, 4))).raku, 'all("13", "14")', 'a named Junction alone';
is f(one(1, 2), :b(3)).raku, 'one("13", "23")', 'a positional Junction alone';

sub three($a, $b, :$c) { "$a$b$c" }
is three(any(1, 2), all(3, 4), :c(none(5, 6))).raku,
    'all(any(none("135", "136"), none("235", "236")), any(none("145", "146"), none("245", "246")))',
    'all before any among the positionals';

class C {
    method m($a, :$b) { "$a$b" }
    multi method n(Int $a, :$b) { "$a$b" }
}
is C.m(any(1, 2), :b(all(3, 4))).raku, 'any(all("13", "14"), all("23", "24"))', 'a method';
is C.n(any(1, 2), :b(all(3, 4))).raku, 'any(all("13", "14"), all("23", "24"))', 'a multi method';

multi sub g(Int $a, :$b) { "$a$b" }
is g(any(1, 2), :b(all(3, 4))).raku, 'any(all("13", "14"), all("23", "24"))', 'a multi sub';

# The nesting decides the truth value.
sub same($a, :$b) { $a == $b }
nok ?same(any(1, 2), :b(all(1, 2))), 'no single value equals both';
