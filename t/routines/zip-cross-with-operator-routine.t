use Test;

# `:with` of `zip` and `cross`, and the reducer of `.reduce` / `.produce`,
# take an operator's routine by its associativity.

plan 14;

is-deeply cross((2, 3), (3,), (1, 2), :with(&infix:<->)).List, (-2, -3, -1, -2), 'cross folds three lists';
is-deeply cross((2, 3), (3,), (1, 2), :with(&infix:<**>)).List, (8, 512, 27, 19683), 'cross with **';
is-deeply cross((2, 3), (3,), (4, 1), :with(&infix:«<»)).List, (True, False, False, False), 'cross with <';
is-deeply cross((2, 3), (3,), (1, 2), :with(&infix:<,>)).List,
    ((2, 3, 1), (2, 3, 2), (3, 3, 1), (3, 3, 2)), 'cross with ,';
is-deeply cross((2, 3), (3,), (1,), :with(-> $a, $b { "($a$b)" })).List, ('((23)1)', '((33)1)'), 'cross with a block';
is-deeply zip((2, 3), (3, 2), (1, 2), :with(&infix:<,>)).List, ((2, 3, 1), (3, 2, 2)), 'zip with ,';
is-deeply (1, 2 Z, 4, 5 Z, 7, 8).List, ((1, 4, 7), (2, 5, 8)), 'a chained Z,';
is-deeply zip((2, 3), :with(&infix:<->)).List, (-1,), 'a lone list is the list of columns';
is zip((2, 3), (3, 2), (1, 2), :with(&infix:<|>)).raku, '(any(2, 3, 1), any(3, 2, 2)).Seq', 'zip with |';

is-deeply (1, 2, 3).reduce(&infix:<,>), (1, 2, 3), '.reduce with ,';
is (1, 2, 3).reduce(&infix:<|>).raku, 'any(1, 2, 3)', '.reduce with |';
is-deeply ((1, 2), (3, 4), (5, 6)).reduce(&infix:<Z>).List, ((1, 3, 5), (2, 4, 6)), '.reduce with Z';
is-deeply (1, 2, 3).produce(&infix:<,>).List, ((1,), (1, 2), (1, 2, 3)), '.produce with ,';
is-deeply (10, 3, 2).reduce(&infix:<->), 5, '.reduce with -';
