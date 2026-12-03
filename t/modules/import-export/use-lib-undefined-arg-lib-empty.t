use v6;
use Test;

# `use lib`'s argument is evaluated at BEGIN time, before the unit's
# variables hold anything, so `my $d = "x"; use lib $d` names an undefined
# value: an empty repository specification, X::LibEmpty (#20016). A value
# BEGIN time does see (a `constant`, a BEGIN-assigned variable) works.

plan 6;

throws-like q[my $d = 'x'; use lib $d; 1], X::LibEmpty,
    'a variable assigned at run time is still undefined at BEGIN time';
throws-like q[my $d; use lib $d; 1], X::LibEmpty, 'so is one never assigned';
throws-like q[use lib Any; 1], X::LibEmpty, 'a type object is an empty spec';
throws-like q[my $d; use lib $d; 1], X::LibEmpty,
    message => q[Repository specification can not be an empty string.  Did you mean 'use lib "."' ?],
    'with rakudo\'s message';
is EVAL(q[constant D = 'x'; use lib D; 1]), 1, 'a constant is known at BEGIN time';
is EVAL(q[my $d; BEGIN $d = 'x'; use lib $d; 1]), 1, 'so is a BEGIN-assigned variable';
