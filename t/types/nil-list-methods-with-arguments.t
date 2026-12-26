use Test;

# Nil answers Nil only for a method it does not have. The list methods it has
# from Any see it as a list of one, also when they are given an argument.

plan 20;

is-deeply Nil.skip(1).List, (), '.skip(1)';
is Nil.combinations(1).elems, 1, '.combinations(1)';
is Nil.roll(2).elems, 2, '.roll(2)';
is Nil.pick(1).elems, 1, '.pick(1)';
is Nil.flatmap({ 7 }).List, (7,), '.flatmap';
is Nil.collate.elems, 1, '.collate';
is Nil.classify({ 'k' }).keys, ('k',), '.classify';
is Nil.categorize({ 'k' }).keys, ('k',), '.categorize';
is-deeply Nil.nodemap({ 5 }), (5,), '.nodemap';
is-deeply Nil.deepmap({ 5 }), (5,), '.deepmap';
is-deeply Nil.duckmap({ 5 }), (5,), '.duckmap';
is Nil.unique(:as({ 1 })).elems, 1, '.unique(:as)';
is Nil.squish(:as({ 1 })).elems, 1, '.squish(:as)';
is Nil.repeated(:as({ 1 })).elems, 0, '.repeated(:as)';
isa-ok Nil.Supply, Supply, '.Supply';
is-deeply (quietly Nil.split(',')).List, ('',), '.split';
is-deeply Nil.no-such-method(1), Nil, 'a method it does not have';
is-deeply (Nil)[3], Nil, 'a subscript';

is-deeply (Nil, 1).classify({ 'k' })<k>, [Any, 1], 'a Nil in a bucket of .classify';
is-deeply (1, 2).categorize({ 'k' }, :as({ Nil }))<k>, [Any, Any], '... and as the :as of .categorize';
