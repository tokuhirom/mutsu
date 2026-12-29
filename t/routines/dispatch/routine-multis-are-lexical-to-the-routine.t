use Test;

# The `multi` candidates a routine declares are lexical to it: a routine it
# calls does not see them, and it does not see those of the called one (#25475).

plan 15;

sub one { multi f(Int $x) { '1' }; f(4) }
sub two { multi f(Int $x) { '2' }; one() ~ f(6) }
is two(), '12', 'a family of the same name in the called routine';
is one(), '1', 'the called routine on its own';
is two(), '12', 'and once more';

sub two-code { multi f(Int $x) { '2' }; one() ~ &f(6) }
is two-code(), '12', 'called as &f(...)';

sub one-with(&g) { multi f(Int $x) { '1' }; f(4) ~ g() }
sub two-block { multi f(Int $x) { '2' }; one-with({ f(6) }) }
is two-block(), '12', 'a block of the caller calls the candidates of the caller';

sub two-map { multi f(Int $x) { '2' }; (1, 2).map({ one() ~ f($_) }).join('|') ~ f(6) }
is two-map(), '12|122', 'inside a map';

sub pair-one { multi p(Int $x) { '1i' }; multi p(Str $x) { '1s' }; p(4) ~ p('a') }
sub pair-two { multi p(Int $x) { '2i' }; multi p(Str $x) { '2s' }; p(1) ~ pair-one() ~ p('b') }
is pair-two(), '2i1i1s2s', 'two candidates each';

sub proto-one { proto q($) {*}; multi q(Int $x) { '1' }; q(4) }
sub proto-two { proto q($) {*}; multi q(Int $x) { '2' }; proto-one() ~ q(6) }
is proto-two(), '12', 'with a proto each';

sub dies { multi f(Int $x) { '1' }; die 'no' if @_; f(4) }
sub two-try { multi f(Int $x) { '2' }; try dies(1); f(6) ~ dies() }
is two-try(), '21', 'after the called routine died';

sub gives { multi f(Int $x) { '1' }; -> $y { f($y) } }
sub two-gives { multi f(Int $x) { '2' }; my &c = gives(); c(1) ~ f(6) ~ c(2) }
is two-gives(), '121', 'a closure keeps the candidates of its routine';

class A { method m { multi f(Int $x) { 'm' }; one() ~ f(1) } }
is A.m, '1m', 'a method that declares a family';

sub op-one { multi sub infix:<+++>(Int $a, Int $b) { '1' }; 1 +++ 2 }
sub op-two { multi sub infix:<+++>(Int $a, Int $b) { '2' }; op-one() ~ (1 +++ 2) }
is op-two(), '12', 'operators';

# A family two levels down has the body it is written with.
sub deep {
    sub in { multi f(Int $x) { 'i' }; f(3) }
    multi f(Str $x) { 's' }
    in() ~ f('x')
}
is deep(), 'is', 'a family in a sub of the routine';
sub deep-same {
    sub in { multi f(Int $x) { 'i' }; f(3) }
    multi f(Int $x) { 'o' }
    in()
}
is deep-same(), 'i', 'over one of the same signature';
sub deep-calls {
    sub in { multi f(Int $x) { 'i' }; one() ~ f(1) }
    multi f(Str $x) { 's' }
    in() ~ f('x') ~ one()
}
is deep-calls(), '1is1', 'which calls another routine';
