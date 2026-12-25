use Test;

# A routine called from a loop, block or `when` of a gather body suspends the
# gather too (#23847), and so does an `await` below them in a `start` block.

plan 22;

sub pull($seq, $n) {
    my $it := $seq.iterator;
    my @got;
    for ^$n {
        my $v := $it.pull-one;
        last if $v =:= IterationEnd;
        @got.push($v);
    }
    @got.join(' ')
}

sub count($n is copy) { loop { take $n++ } }
sub two($n) { take $n; take $n * 10; $n }

# -- an endless callee

is pull((gather { loop { count(2) } }), 3), '2 3 4', 'in loop';
is pull((gather { while 1 { count(2) } }), 3), '2 3 4', 'in while';
is pull((gather { repeat { count(2) } while 1 }), 3), '2 3 4', 'in repeat';
is pull((gather { my $q = 0; { my $z = 3; count($z) }; $q++ }), 3), '3 4 5', 'in a bare block';
is pull((gather { given 5 { my $z = $_; when 5 { count($z) } } }), 3), '5 6 7', 'in when';
is pull((gather { given 5 { when 4 { }; default { count($_) } } }), 3), '5 6 7', 'in default';

# -- the construct goes on where it was

is pull((gather { my $k = 0; while $k < 3 { two($k); $k++ }; take 'e' }), 9),
    '0 0 1 10 2 20 e', 'while';
is pull((gather { loop (my $k = 0; $k < 2; $k++) { my $z = $k + 1; two($z); take "z$z" }; take 'e' }), 9),
    '1 10 z1 2 20 z2 e', 'a loop with a step';
is pull((gather { my $k = 0; repeat { two($k); $k++ } until $k == 2; take 'e' }), 9),
    '0 0 1 10 e', 'repeat';
is pull((gather { my $k = 1; while $k < 3 { my $r = 100 + two($k); take $r; $k++ } }), 9),
    '1 10 101 2 20 102', 'the operands around the call';
is pull((gather { for 1..2 -> $x { { my $y = $x + 5; two($y); take $y }; take $x } }), 9),
    '6 60 6 1 7 70 7 2', 'a block in a for';
is pull((gather { for 1..3 { when 2 { two($_) }; default { two($_ + 50) } } }), 9),
    '51 510 2 20 53 530', 'when and default in a for';
is pull((gather { given 5 { two($_); take $_; given 6 { two($_) }; take $_ } }), 9),
    '5 50 5 6 60 5', 'the topic of nested givens';
is pull((gather { if 1 { my $z = 5; two($z); take $z }; take 'e' }), 9), '5 50 5 e', 'a branch';
is pull((gather { my $k = 0; while $k++ < 4 { next if $k %% 2; two($k); last if $k == 3 }; take 'e' }), 9),
    '1 10 3 30 e', 'next and last';
is pull((gather { OUT: while 1 { while 1 { two(1); last OUT } }; take 'e' }), 9), '1 10 e', 'last with a label';

{
    my @log;
    my $it := (gather {
        { my $q = 1; ENTER { @log.push('e') }; LEAVE { @log.push("l$q") }; two(3); $q = 2 }
        take 1
    }).iterator;
    $it.pull-one;
    is @log.join(' '), 'e', 'LEAVE does not run while the block is suspended';
    $it.pull-one for ^2;
    is @log.join(' '), 'e l2', 'but at its end';
}
{
    my @c;
    my $it := (gather { my $k = 0; while $k < 3 { my $z = $k; @c.push({ $z }); two($z); $k++ } }).iterator;
    $it.pull-one for ^7;
    is @c.map({ .() }).join(' '), '0 1 2', 'each iteration keeps its own variable';
}

# -- await

sub later($n) { await Promise.in(0.01); $n + 1 }
is (await start { my $r = 0; my $k = 0; while $k < 3 { my $z = $k; $r += later($z); $k++ }; $r }), 6,
    'await in while';
is (await start { my $r = 0; given 5 { my $q = $_; $r += later($q); when 5 { $r += later($_) } }; $r }), 12,
    'await in given and when';
is (await start { my $r = 0; { my $q = 7; $r += later($q); LEAVE { $r += 100 } }; $r }), 108,
    'await in a bare block';
