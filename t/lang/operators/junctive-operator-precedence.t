use Test;

# Junction and set operators bind tighter than `..`, `but`, `cmp` and their
# kind, which are non-associative (#24492).

plan 27;

is-deeply (1..3 | 5).raku, "any(1..3, 1..5)", '`..` takes the whole junction as its endpoint';
is-deeply ((1 | 2) + 1).raku, 'any(2, 3)', 'an additive operator still wants the parentheses';
is-deeply (1 | 2 + 1).raku, 'any(1, 3)', '`+` binds tighter than `|`';
is-deeply (1 & 2 | 3).raku, 'any(all(1, 2), 3)', '`&` binds tighter than `|`';
is-deeply (3 | 1 & 2).raku, 'any(3, all(1, 2))', '... on either side';
is-deeply (1 | 2 cmp 1).raku, 'any(Order::Same, Order::More)', '`|` binds tighter than `cmp`';
is-deeply (1 (|) 2 cmp 1 (|) 2), Same, 'so does `(|)`';
is-deeply (1 (&) 1 (|) 2), set(1, 2), '`(&)` binds tighter than `(|)`';

{
    my role R { method tag { 'R' } }
    is (1 (|) 2 but R).tag, 'R', '`but` takes the whole set';
    is (1 (|) 2 but R).elems, 2, '... with its elements';
    is ('a' ~ 'b' but R), 'ab', '... and the whole of a `~`';
}

is-deeply (1 ?| 0), True, '`?|` answers a Bool';
is-deeply (0 ?| 1 ?& 0), False, '`?&` binds tighter than `?|`';
is-deeply (1 ?^ 1 ?| 1), True, '`?^` and `?|` are on one level';
is-deeply (0 ?| 0 cmp False), Same, '`?|` binds tighter than `cmp`';

for '1 .. 2 .. 3', '1 cmp 2 cmp 3', '1 <=> 2 leg 3', '1 .. 2 cmp 3', '1 but 2 but 3' -> $code {
    throws-like $code, X::Syntax::NonAssociative, "`$code` is refused";
}
throws-like '1 .. 2 cmp 3', X::Syntax::NonAssociative, left => '..', right => 'cmp',
    'the exception names both operators';

is-deeply (1 .. 2 Z 3 .. 4).elems, 2, 'a looser operator takes ranges';
is-deeply (1 .. 3 (elem) (1 .. 3,)), True, 'a chaining operator does, too';
is-deeply (1 cmp 2 == -1), True, '`cmp` binds tighter than `==`';
is-deeply [1 .. 1 + 2], [1, 2, 3], '`..` takes sums';
is-deeply [1 ..^ 2 * 2], [1, 2, 3], '... and products';
is-deeply (1 (|) 2 .. 5).min, set(1, 2), 'a set is a range endpoint as it is';
