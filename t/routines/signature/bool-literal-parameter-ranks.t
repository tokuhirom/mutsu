use Test;

# `multi f(True)` takes a Bool and smartmatches it against `True`, which every
# value passes; `multi f(False)` never matches. Either is a refined `Bool`, so
# it is narrower than a plain one (#23112). The warnings about it are expected.

plan 11;

{
    multi sub t(True)  { 'yes' }
    multi sub t(False) { 'no' }
    is (t($_) for True, False, True).join(' '), 'yes yes yes', 'True takes every Bool';
}
{
    multi sub t(False) { 'no' }
    multi sub t(True)  { 'yes' }
    is (t($_) for True, False).join(' '), 'yes yes', 'in either order';
}
{
    multi sub t(Bool $) { 'Bool' }
    multi sub t(True)   { 'True' }
    is t(False), 'True', 'True is narrower than a plain Bool';
}
{
    multi sub t(False)  { 'False' }
    multi sub t(Bool $) { 'Bool' }
    is t(False), 'Bool', 'False never matches';
}
{
    multi sub t(True) { 'first' }
    multi sub t(True) { 'second' }
    is t(True), 'first', 'of two the first declared wins';
}
{
    multi sub t(Any $x, True)  { 'True' }
    multi sub t(Int $x, False) { 'False' }
    is t(5, False), 'True', 'a False candidate is out whatever its other types';
}
{
    multi sub t(Int $) { 'Int' }
    multi sub t(True)  { 'True' }
    is t(5), 'Int', 'an Int is no Bool argument';
    is t(True), 'True', 'a Bool is';
}
{
    sub only(False) { 'bound' }
    my $value = False;
    dies-ok { only($value) }, 'an only sub with a False parameter refuses False';
    sub takes(True) { 'bound' }
    is takes($value), 'bound', 'and one with True takes it';
    is &takes.signature.raku, ':(Bool::True)', 'the signature shows the value';
}
