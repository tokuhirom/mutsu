use Test;

# The forms of `given` and `with` that keep their topic in a slot of the
# routine (#19613): a match against a type name, a `when` ladder with no
# `default`, and a plain `-> $x`. Everything runs twice: the first match at a
# place takes another way than the later ones.

plan 63;

constant RX = /5/;
class Named { method ACCEPTS($x) { $x ~~ Int } }
subset Small of Int where * < 9;

sub by-type($o) { with $o { return 'str' if $_ ~~ Str; return 'int' if $_ ~~ Int:D }; 'other' }
sub by-constant($o) { given $o { $_ ~~ RX ?? ~$/ !! 'no' } }
sub by-class($o) { given $o { so $_ ~~ Named } }
sub by-subset($o) { given $o { $_ !~~ Small } }

for 1, 2 -> $run {
    is by-type('a'), 'str', "a match against a type in a with, run $run";
    is by-type(5), 'int', "the next match, run $run";
    is by-type(1.5), 'other', "no match, run $run";
    is by-constant('a5b'), '5', "a type-like name that holds a regex, run $run";
    is-deeply by-class(5), True, "a class with its own ACCEPTS, run $run";
    is-deeply by-subset(10), True, "a negated match against a subset, run $run";
}

# The match puts an enclosing topic back.
sub inside-array() {
    my @a = 5, 6;
    my $seen = '';
    given @a { for 1 .. 2 { $seen ~= $_ ~~ Int } }
    "$seen @a[]"
}
sub inside-scalar() {
    my $o = 'out';
    given $o { given 3 { $_ ~~ Int }; $_ ~= '!' }
    $o
}
for 1, 2 -> $run {
    is inside-array(), 'TrueTrue 5 6', "an array around the loop is left alone, run $run";
    is inside-scalar(), 'out!', "a scalar topic around the match is still the topic, run $run";
}

# A ladder that ends in a `when`.
sub ladder($o) { given $o { when Str { 'str' }; when Small { 'small' }; when 10 { 'ten' } } }
sub typed-last($o) { given $o { when 10 { 'ten' }; when Str { 'str' } } }
sub regex-last($o) { given $o { when /x/ { 'x' } } }
sub stores($o) { my $r = 'none'; given $o { when Str { $r = 'str' }; when Int { $r = 'int' } }; $r }
sub proceeds($o) { my $r = ''; given $o { when Int { $r ~= 'a'; proceed }; when 5 { $r ~= 'b' } }; $r }
sub returns($o) { given $o { when Str { return 1 }; when Int { return 2 } }; 3 }
sub before($o) { given $o { my $t = 4; when $t { "is $t" } } }
sub finish() { succeed 'from a call' }
sub succeeds($o) { given $o { when Int { finish(); 'not here' } } }

for 1, 2 -> $run {
    is ladder('a'), 'str', "the first clause, run $run";
    is ladder(10), 'ten', "the last clause, run $run";
    is-deeply ladder(11), False, "no clause, a literal last, run $run";
    is-deeply typed-last(11), 0, "no clause, a type last, run $run";
    nok regex-last('y').defined, "no clause, a regex last, run $run";
    is stores(5), 'int', "a clause that stores, run $run";
    is proceeds(5), 'ab', "proceed goes on to the last clause, run $run";
    is returns(1.5) ~ returns(5), '32', "clauses that return, run $run";
    is before(4), 'is 4', "a statement ahead of the clause, run $run";
    is succeeds(5), 'from a call', "a succeed in a callee, run $run";
}
is-deeply (do for 1 .. 3 { given $_ { when 2 { 'two' } } }), (False, 'two', False).Seq.List,
    'the values of a loop over such a ladder';

# A plain `-> $x` leaves `$_` as it was.
sub pointy($o) { $_ = 'outer'; given $o -> $x { "$_ $x" } }
sub same-name() { my $x = 5; my $r = do given $x + 1 -> $x { $x }; "$r $x" }
is pointy(5), 'outer 5', 'given -> $x does not set the topic';
is same-name(), '6 5', 'the parameter hides a variable of its name for the block only';

# The same, left by an exception, in a program that reads names at run time.
sub by-name() { CORE::<&say> }
sub dies($x) { die 'x' }
sub after-exception() {
    $_ = 'outer';
    my $k = 5;
    try { given $k { given $_ { dies($_) }; $_ = 8 }; 1 }
    $_
}
sub after-with() {
    $_ = 'outer';
    my $k = 5;
    try { with $k { given 7 { dies($_) }; $_ = 8 }; 1 }
    $_
}
is after-exception(), 'outer', 'an exception in nested topicalizers restores the topic';
is after-with(), 'outer', 'also out of a with';
sub empty-pointy($o) { given $o -> $x { } }
is-deeply empty-pointy(5), Nil, 'a pointy block with no statement';
sub kept($o) { my @c; given $o -> $x { @c.push({ $x }) }; @c[0]() }
is kept(1) ~ kept(2), '12', 'a closure keeps its own parameter';
dies-ok { given 5 -> $x { $x = 3 } }, 'the parameter is read-only';

# A `succeed` in a call that stands ahead of the clauses ends the block too.
is (do given 5 { finish(); when 6 { 'six' } }), 'from a call', 'ahead of a last when';
is (do given 5 { finish(); when 6 { 'six' }; default { 'other' } }), 'from a call', 'ahead of a default';

# A parameter is read-only wherever the block stands.
sub writes($o) { given $o -> $x { $x = 3 } }
dies-ok { writes(5) }, 'an assignment to the parameter of a block that ends a sub';

# A lazy gather suspends in a routine called from a block with variables.
sub count($n is copy) { loop { take $n++ } }
sub pull($seq) { my $it := $seq.iterator; (^3).map({ $it.pull-one }).join(' ') }
is pull(gather { given 5 { my $z = $_; count($z) } }), '5 6 7', 'a given with a variable';
is pull(gather { given 5 { my $z = $_; when 5 { count($z) } } }), '5 6 7', '... and a last when';
is pull(gather { given 5 { my $z = $_; when 5 { count($z) }; default { } } }), '5 6 7', '... and a default';
is (await start { my $r = 0; given 5 { my $q = 1; await Promise.in(0.01); $r = $_ + $q }; $r }), 6,
    'an await in such a block';

is pull(gather { given 5 { my $q = 1; given 6 { count($_) }; take $_ } }), '6 7 8', 'nested givens';
is (gather { given 5 { my $q = 3; given 6 { take $_; take $_ * 10 }; take $_ + $q }; take 'e' }).join(' '),
    '6 60 8 e', 'a variable of the outer one after the inner one';
sub out($n) { take $n; succeed $n + 1 }
is pull(gather { given 5 { when 5 { out(1); take 'no' }; default { } }; take 'e'; take 'f' }), '1 e f',
    'the succeed of a routine that took ends the block';

# A ladder below a variable of the block.
sub ladder-tail($v) { given $v { my $q = 1; when 5 { 'five' } } }
sub ladder-default($v) { given $v { my $q = 1; when 5 { 'five' }; default { 'other' } } }
is ladder-tail(5), 'five', 'a last when below a variable matches the topic';
is ladder-default(5), 'five', '... and a when before a default';
is ladder-default(6), 'other', '... and the default';
is (do { given 5 { my $q = 1; when 5 { 'five' }; default { 'other' } } }), 'five', '... in a do block';

{
    my $o = 5;
    is pull(gather { given $o { given $_ + 1 { take $_; take $_ * 10 }; take $_ } }), '6 60 5',
        'nested topics of a suspended gather stay apart';
}

sub pushes($o) { given $o -> $x { $x.push(3); $x } }
dies-ok { pushes(Int) }, 'a push to an undefined parameter is refused';
is-deeply pushes([1]), [1, 3], 'a push to an array is not';

given Nil -> $x { ok $x === Nil, 'a literal Nil stays Nil' }
given (Nil) -> $x { ok $x === Nil, '... in parentheses too' }
