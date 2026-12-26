use v6;
use Test;

# `.max(&by, :k)` and its kin answer every element that ties under `by`.

plan 15;

is-deeply <a bb cc>.max(*.chars, :kv).List, (1, 'bb', 2, 'cc'), '.max with :kv';
is-deeply <a bb cc>.max(*.chars, :k).List, (1, 2), '... :k';
is-deeply <a bb cc>.max(*.chars, :v).List, ('bb', 'cc'), '... :v';
is <a bb cc>.max(*.chars, :p).map(*.raku).join(' '), '1 => "bb" 2 => "cc"', '... :p';
is-deeply <a bb c>.min(*.chars, :k).List, (0, 2), '.min';
is-deeply <a bb c>.min(:by(*.chars), :k).List, (0, 2), 'the mapper as :by';
is-deeply max(<a bb cc>, :by(*.chars), :k).List, (1, 2), 'the sub max';
is-deeply <a bb cc>.max({ $^a.chars <=> $^b.chars }, :k).List, (1, 2), 'a comparator';
is-deeply (Int, 3, 5).max(* % 2, :k).List, (1, 2), 'undefined elements are left out';
is-deeply <b a>.max(&[leg], :k).List, (0,), 'one extremum';
is-deeply (3, 1, 3).max(:k).List, (0, 2), 'without a mapper';

is-deeply (3, 1, 3).max(:k, :v).List, (0, 2), ':k wins over :v';
is-deeply (3, 1, 3).max(:kv, :v).List, (3, 3), ':v over :kv';
is-deeply (3, 1, 3).max(:p, :kv).List, (0, 3, 2, 3), ':kv over :p';
is (3, 1, 3).max(:!k), 3, 'a negated adverb asks for nothing';
