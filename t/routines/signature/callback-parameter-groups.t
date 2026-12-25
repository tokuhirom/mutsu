use Test;

# `.map` and `.grep` hand a callback as many elements as it has positional
# parameters. A routine says how many through its proto (#23872).

plan 30;

is-deeply (1, 2, 3, 4).map(&infix:<+>).List, (3, 7), '.map(&infix:<+>) takes two at a time';
is-deeply (1, 2, 3).map(&infix:<+>).List, (3, 3), 'a short last group reaches the routine';
my @a = 1, 2, 3, 4;
is-deeply @a.map(&infix:<*>).List, (2, 12), 'over an array';
is-deeply (1..Inf).map(&infix:<*>)[^3], (2, 12, 30), 'over an infinite range';
is-deeply (gather { take $_ for ^6 }).map(&infix:<+>).List, (1, 5, 9), 'over a gather';
is-deeply (1, 2, 3).map(&uc).List, ('1', '2', '3'), 'a routine of one parameter';

is-deeply (0, 0, 1, 2).grep(&infix:<==>).List, ((0, 0),), '.grep(&infix:<==>) tests pairs';
is-deeply @a.grep(&infix:<<<>>).List, ((1, 2), (3, 4)), 'over an array';
is-deeply (1..Inf).grep(&infix:<%>)[^2], ((1, 2), (3, 4)), 'over an infinite range';
is-deeply (gather { take $_ for ^10 }).grep(-> $a, $b { $a < $b })[^2], ((0, 1), (2, 3)),
    'a pointy block over a gather';
is-deeply (1..Inf).lazy.grep(-> $a, $b { $b %% 4 })[^2], ((3, 4), (7, 8)),
    'a pointy block over a lazy range';
throws-like { (1, 2, 3).grep(&infix:<==>).elems }, X::AdHoc, message => /'Too few positionals'/,
    '.grep refuses a short last group';
is-deeply (0, 0, 1, 2).grep(&infix:<==>, :k).List, (0, 1, 2, 3),
    'an adverbed .grep tests one element at a time';
throws-like { (1, 2).grep(-> $a, $b { True }, :k).elems }, Exception,
    'and refuses a block that needs two';

{
    my proto f($, $) {*}
    multi f($a, $b) { "$a-$b" }
    is-deeply (1, 2, 3, 4).map(&f).List, ('1-2', '3-4'), 'the proto of a user multi says how many';
}

# --- .hyper and .race
is-deeply (1, 2, 3, 4).hyper.map(-> $a, $b { $a + $b }).List, (3, 7), '.hyper.map of a pointy block';
is-deeply (1, 2, 3).hyper.map(-> $a, $b? { $b // 'none' }).List, (2, 'none'), 'with an optional parameter';
is-deeply (1, 2, 3, 4).hyper.map(&infix:<+>).List, (3, 7), '.hyper.map of a routine';
is-deeply (1, 2, 3, 4).race.grep(-> $a, $b { $a < $b }).List.sort.List, ((1, 2), (3, 4)), '.race.grep';
is-deeply (1..10).hyper(:batch(3)).map(-> $a, $b { $a + $b }).List, (3, 7, 11, 15, 19),
    'no batch splits a group';

# --- the methods that apply a callback to each element alone
for <deepmap duckmap nodemap> -> $method {
    throws-like { (1, 2)."$method"(-> $a, $b { $a }) }, X::AdHoc,
        message => ".$method only supports Callables with a single parameter, got 2",
        ".$method refuses a block of two parameters";
    is-deeply (1, 2)."$method"(-> $a { $a + 1 }).List, (2, 3), ".$method takes one of one";
}
throws-like { (1, 2).deepmap(&atan2) }, X::AdHoc, 'and a routine of two';

# --- Range.ACCEPTS
throws-like { (1..3).ACCEPTS(Mu) }, X::Range::Incomparable, 'Range.ACCEPTS(Mu)';
ok (1..3).ACCEPTS(2), 'Range.ACCEPTS(2)';
nok (1..3).ACCEPTS(4), 'Range.ACCEPTS(4)';
