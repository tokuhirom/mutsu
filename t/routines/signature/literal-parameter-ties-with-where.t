use v6;
use Test;

# A literal parameter is its literal's type plus a constraint, so it ties with a
# `where` or a `subset` on the same type, and the first declared wins (#23590).

plan 17;

{
    multi a(Int $x where * > 5) { 'where' }
    multi a(7) { 'literal' }
    is a(7), 'where', 'a where declared before the literal';
}
{
    multi a(7) { 'literal' }
    multi a(Int $x where * > 5) { 'where' }
    is a(7), 'literal', 'a literal declared before the where';
    is a(8), 'where', '... which takes the other values';
}
{
    subset Big of Int where * > 1;
    multi a(Big $x) { 'subset' }
    multi a(7) { 'literal' }
    is a(7), 'subset', 'a subset declared before the literal';
}
{
    multi a(Str $x where *.chars) { 'where' }
    multi a('a') { 'literal' }
    is a('a'), 'where', 'the same with a string';
}
{
    multi a(Int $x) { 'typed' }
    multi a(7) { 'literal' }
    is a(7), 'literal', 'a literal is narrower than its bare type';
    is a(8), 'typed', '... and only for its value';
}
{
    multi a($x where * > 5) { 'where' }
    multi a(7) { 'literal' }
    is a(7), 'literal', 'a literal is narrower than a where on a wider type';
}
{
    multi a(Cool $, Str $ where *.chars) { 'where' }
    multi a(Cool $, 'a') { 'literal' }
    is a(7, 'a'), 'where', 'as a second parameter';
}
{
    multi a($, 'a') { 'literal' }
    multi a(Int $, Str $ where *.chars) { 'where' }
    is a(7, 'a'), 'where', 'another parameter with a narrower type decides';
}
{
    multi a(Int $ where * > 1) { 'where' }
    multi a(7) { 'literal' }
    multi a(Real $) { 'real' }
    is a(7), 'where', 'beside a wider third candidate';
    is a(1), 'real', '... which takes what the others refuse';
}
{
    multi a(Int $, $) { 'first' }
    multi a($ where * > 1, 'a') { 'constrained' }
    multi a(Real $, Stringy $) { 'last' }
    is a(7, 'a'), 'first', 'a constrained candidate in the tier makes no call ambiguous';
}
{
    class C {
        multi method m(Int $x where * > 5) { 'where' }
        multi method m(7) { 'literal' }
        multi method n(7) { 'literal' }
        multi method n(Int $x where * > 5) { 'where' }
        multi method o(Int $x) { 'typed' }
        multi method o(7) { 'literal' }
    }
    is C.m(7), 'where', 'a method with the where first';
    is C.n(7), 'literal', 'a method with the literal first';
    is C.o(7), 'literal', 'a method with a bare type';
    is C.o(8), 'typed', '... for another value';
}
