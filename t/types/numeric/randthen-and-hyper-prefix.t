use v6;
use Test;

plan 20;

# Randthen
is-deeply (0.0 Randthen Int).raku, 'Empty', 'Randthen with an undefined right side is Empty';
is-deeply (5 Randthen Nil).raku, 'Empty', '... also for Nil';
is (5 Randthen 3), 5, 'Randthen with a defined one';

# [Z//]
my $ran = 0;
is-deeply (1, Any Z// ($ran++, 7)).List, (1, 7), 'Z//';
is $ran, 0, 'Z// runs an element only where it is needed';
is-deeply ([Z//] (1, Any), (($ran++), 7)).List, (1, 7), '[Z//]';

# ++« reaches the nested arrays where they are stored
my @a = 1, [2, 3];
my $nested = @a[1];
my @r = ++«@a;
is-deeply $nested, $[3, 4], '++« steps a nested array in place';
is-deeply @a, [2, [3, 4]], '++« steps the array';
@r[1][0] = 50;
is-deeply @a, [2, [3, 4]], 'the result of ++« is another array';
--«@a;
is-deeply $nested, $[2, 3], '--« too';

# Range.new
ok Range.new(-4, 7, :excludes-max) eqv (-4..^7), 'Range.new(:excludes-max) eqv ..^';
ok Range.new(1, 5, :excludes-min) eqv (1^..5), 'Range.new(:excludes-min) eqv ^..';
ok Range.new(1, 5, :excludes-min, :excludes-max) === (1^..^5), 'Range.new with both ===';

# Pair.new
my $k = (1, 2);
is Pair.new($k, 5).raku, '(1, 2) => 5', 'Pair.new keeps the key without its container';
ok Pair.new($k, 5).key === $k, '... and the key is the same list';
my $v = 1;
my $p = Pair.new('a', $v);
$p.value = 2;
is $v, 2, 'Pair.new keeps the container of the value';

# A line break before an adverb of a quote
is (EVAL "q\n:c (a\{1 + 1}b)"), 'a2b', 'q, a line break and an adverb';
is (EVAL "Q\n:s\n:c [a\{1 + 1}]"), 'a2', 'Q with a line break before each adverb';
is-deeply (EVAL "q\n:w /a b/"), ('a', 'b'), 'q, a line break and :w';
is-deeply (EVAL "qq\t:w /a b/"), ('a', 'b'), 'qq, a tab and :w';
