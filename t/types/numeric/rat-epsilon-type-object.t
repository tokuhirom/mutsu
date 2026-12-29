use v6;
use Test;

# The epsilon of `Num.Rat` is a `Real:D` (#25256).

plan 3;

throws-like { 1.5e0.Rat(Int) }, X::Parameter::InvalidConcreteness, '.Rat of a type object',
    message => /"Parameter 'epsilon' of routine 'Rat' must be an object instance"/;
throws-like { 1.5e0.FatRat(Int) }, X::Parameter::InvalidConcreteness, '.FatRat of one';
is 1.5.Rat(Int), 1.5, 'a Rat ignores it';
