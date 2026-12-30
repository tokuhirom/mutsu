use Test;

# Operands that have no number or no set are refused, a sequence of numbers
# ends at a Duration and at the only element of a set, and the accessor of
# `my $.x` counts as a method of its class.

plan 41;

# --- sequences ---
is-deeply (0.5 ... Duration.new(3)).List, (0.5, 1.5, 2.5), 'counts up to a Duration';
is-deeply (3 ... Duration.new(1)).List, (3, 2, 1), 'counts down to a Duration';
is-deeply (1 ... Duration.new(2.5)).List, (1, 2), 'a Duration between two terms';
is-deeply (1 ...^ Duration.new(3)).List, (1, 2), 'a Duration that is left out';
is-deeply (1, 2, 4 ... Duration.new(16)).List, (1, 2, 4, 8, 16), 'a geometric sequence to a Duration';
is-deeply (-1 ... set(1)).List, (-1, 0, 1), 'ends at the only element of a Set';
is-deeply (-1 ... bag(1)).List, (-1, 0, 1), 'ends at the only element of a Bag';
is-deeply (1 ... set(1)).List, (1,), 'the first term is the element';
is-deeply (1, * + 1 ... bag(3)).List, (1, 2, 3), 'a closure sequence ends there too';
is-deeply (1, * + 1 ...^ mix(3)).List, (1, 2), 'and leaves it out';
is-deeply (1 ... set(2, 3))[^4], (1, 2, 3, 4), 'a set of two elements accepts no term';

# --- Failure as an operand ---
for '+', '-', '*', '/', '%', '**', '+&', 'gcd', '==', '<', '<=>' -> $op {
    throws-like "Failure $op 2", X::Parameter::InvalidConcreteness, "Failure $op 2";
}
throws-like '-Failure', X::Parameter::InvalidConcreteness, 'negating Failure';
throws-like '1 (-) Failure', X::Parameter::InvalidConcreteness, '1 (-) Failure';
throws-like '1 (elem) Failure', X::Parameter::InvalidConcreteness, '1 (elem) Failure';

# --- Mu ---
throws-like '1 (-) Mu', X::Method::NotFound, method => 'Set', '1 (-) Mu';
throws-like 'Mu ~| "a"', X::Multi::NoMatch, 'Mu ~| "a"';
throws-like '1 (elem) Mu', X::Multi::NoMatch, '1 (elem) Mu';
throws-like 'Mu =~= 1', X::Multi::NoMatch, 'Mu =~= 1';
throws-like 'set(1) =~= 1', X::Method::NotFound, method => 'abs', 'a Set beside =~=';
throws-like 'Int =~= 1', X::Parameter::InvalidConcreteness, 'Int beside =~=';

# --- imaginary allomorphs ---
throws-like '<1i> div 1', X::Numeric::Real, '<1i> div 1';
throws-like '<1i> +& 1', X::Numeric::Real, '<1i> +& 1';

# --- the seconds of a Duration and an Instant are finite ---
throws-like 'Duration.new(3) + NaN', X::Numeric::CannotConvert, 'Duration + NaN';
throws-like 'now - Inf', X::Numeric::CannotConvert, 'Instant - Inf';
is-deeply NaN - Duration.new(3), NaN, 'a number minus a Duration is a number';

# --- class-level accessors ---
for 'class C { my $.x = 4; method x { 42 } }', 'class C { method x { 42 }; our $.x = 4 }',
    'class C { my @.x; method x { 42 } }' -> $code {
    throws-like $code, Exception, message => /"already has a method 'x'"/, $code;
}
{
    my class C { my $.x = 4; method !x { 5 }; method y { $.x + self!x } }
    is C.y, 9, 'a private method of the name is another method';
}
{
    my class A { my $.x = 4 }
    my class B is A { method x { 5 } }
    is-deeply (A.x, B.x), (4, 5), 'a subclass overrides the accessor';
}
