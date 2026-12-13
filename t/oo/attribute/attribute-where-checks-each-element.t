use v6;
use Test;

# A `where` on an `@` or `%` attribute refines the element type: each element
# (each value of a hash) is checked, never the collection (#21857).

plan 6;

class F { has Pair @.checks where .value ~~ Str | Regex | List }
is-deeply F.new(checks => [msg => 'x', re => <a b>]).checks.elems, 2,
    'a typed @ attribute with a where on the element';
throws-like { F.new(checks => [a => 1]) }, X::TypeCheck::Assignment,
    'an element failing the where dies';

class G { has %.h where * ~~ Int; has @.a where *.elems > 1 }
is G.new(h => {a => 1}).h<a>, 1, 'each hash value is checked';
throws-like { G.new(h => {a => 'x'}) }, X::TypeCheck::Assignment, 'a bad hash value dies';
throws-like { G.new(a => [1, 2]) }, X::TypeCheck::Assignment,
    'the where sees an element, not the array';
is G.new.a.elems, 0, 'an empty array passes';
