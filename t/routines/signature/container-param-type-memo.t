use Test;

# A plain built-in List/Array/Hash's parameter type checks are memoized per
# (container kind, type). The memo must answer exactly what the full check
# does, and must not leak an answer across a scope that rebinds the name.

plan 14;

sub pos(@a) { @a.elems }
sub assoc(%h) { %h.elems }
sub typed-pos(Positional $p) { 'pos' }
sub typed-iter(Iterable $i) { 'iter' }
sub typed-assoc(Associative $a) { 'assoc' }

# Repeat each call so a second answer comes from the memo.
for ^2 {
    is pos([1, 2, 3]), 3, 'Array binds to an @ parameter';
    is pos((1, 2)), 2, 'List binds to an @ parameter';
}
is assoc({ a => 1 }), 1, 'Hash binds to a % parameter';
is typed-pos([1]), 'pos', 'Array is Positional';
is typed-iter((1, 2)), 'iter', 'List is Iterable';
is typed-assoc({ a => 1 }), 'assoc', 'Hash is Associative';

for ^2 {
    throws-like { typed-assoc([1, 2]) }, X::TypeCheck::Binding,
        'Array is not Associative';
}
throws-like { typed-pos({ a => 1 }) }, X::TypeCheck::Binding,
    'Hash is not Positional';

# A lexical class of a core role's name means that class in its scope.
{
    my class Positional { }
    sub shadowed(Positional $p) { 'shadowed' }
    throws-like { shadowed([1]) }, X::TypeCheck::Binding,
        'a lexical Positional class does not accept an Array';
}
is typed-pos([1]), 'pos', 'the core Positional still accepts an Array outside';

# An itemized Array is still Positional.
is typed-pos($[1, 2]), 'pos', 'an itemized Array is Positional';
