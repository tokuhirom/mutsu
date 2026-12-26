use Test;

# `::NAME` declares the routine `NAME`.

plan 11;

sub ::one { 1 }
is one(), 1, 'sub';
is &one.name, 'one', 'the name has no colons';
my sub ::two($a) { $a * 2 }
is two(4), 8, 'my sub with a signature';
multi sub ::three(Int) { 'Int' }
multi ::three(Str) { 'Str' }
is three(1) ~ three('a'), 'IntStr', 'multi, with and without sub';
proto sub ::four($) {*}
multi sub ::four($a) { $a }
is four(4), 4, 'proto';
my $five = sub ::five { 5 };
is $five.name, 'five', 'a sub as a value';

class C {
    method ::six { 6 }
    submethod ::seven { 7 }
    method !::eight { 8 }
    method nine { self!eight + 1 }
    multi method ::ten(Int) { 10 }
}
is C.six, 6, 'method';
is C.new.seven, 7, 'submethod';
is C.nine, 9, 'private method';
is C.ten(1), 10, 'multi method';

grammar G { token ::x { a } }
is G.parse('a', :rule<x>), 'a', 'token';
