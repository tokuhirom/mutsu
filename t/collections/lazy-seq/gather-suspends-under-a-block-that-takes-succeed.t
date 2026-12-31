use Test;

# A program that says `succeed` anywhere has every block with a clause take one.
# Such a block does not keep a routine it calls from suspending the gather.

plan 9;

sub count($n is copy) { loop { take $n++ } }
sub two($n) { take $n; take $n * 10; $n }
sub out($n) { take $n; succeed $n + 1 }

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

is pull((gather { given 5 { when 5 { count(2) } } }), 3), '2 3 4', 'a when in a given';
is pull((gather { given 5 { my $z = $_; when 5 { count($z) } } }), 3), '5 6 7',
    '... with a variable of the block';
is pull((gather { given 5 { count(3); when 5 { } } }), 3), '3 4 5', '... beside the when';
is pull((gather { for 1..3 { when 2 { count(2) } } }), 3), '2 3 4', 'in a for';
is pull((gather { $_ = 5; when 5 { count(2) } }), 3), '2 3 4', 'in the gather itself';
is pull((gather { given 5 { two(1); when 4 { }; two(2) }; take 'e' }), 9), '1 10 2 20 e',
    'the block goes on where it was';
is pull((gather { given 5 { when 5 { out(1); take 'no' } }; take 'e' }), 9), '1 e',
    'the succeed of a routine that took ends the clause';
is pull((gather { given 5 { out(1); take 'no'; when 5 { } }; take 'e' }), 9), '1 e',
    '... and the block outside of a clause';
is (await start { my $r = 0; given 5 { when 5 { await Promise.in(0.01); $r = $_ } }; $r }), 5,
    'await in such a block';
