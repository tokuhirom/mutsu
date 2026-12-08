use Test;

# Every evaluation of one `gather` literal shares the literal's body
# statements (#19680). The lists it creates must still be independent:
# each has its own captured variables and its own suspended position.

plan 5;

sub upto($n) { gather for 1..$n -> $i { take $i * 10 } }

my @lists = (1..3).map: { upto($_) };
is @lists[2].join(','), '10,20,30', 'the third list sees its own $n';
is @lists[0].join(','), '10', 'the first list sees its own $n';

# Interleaved pulls from two lists of the same literal.
my $a = upto(4).iterator;
my $b = upto(4).iterator;
my @seen;
@seen.push: $a.pull-one;
@seen.push: $b.pull-one;
@seen.push: $a.pull-one;
@seen.push: $a.pull-one;
@seen.push: $b.pull-one;
is @seen.join(','), '10,10,20,30,20', 'two lists resume independently';

# Recursive gathers: each level is a fresh list of the same literal.
sub parts($n) {
    gather loop (my $i = $n; $i > 0; $i--) {
        if $i == $n { take [$i] }
        else { for parts($n - $i) -> $rest { take [$i, |$rest] if $rest[0] <= $i } }
    }
}
is parts(5).elems, 7, 'recursive gather counts the partitions of 5';
is parts(4).map(*.join('+')).join(' '), '4 3+1 2+2 2+1+1 1+1+1+1',
    'recursive gather yields them in order';
