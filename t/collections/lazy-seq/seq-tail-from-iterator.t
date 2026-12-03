use Test;

# #20061: `Seq.new` over a PredictiveIterator records the iterator for
# `.tail`, keyed by the Seq's identity. A Seq made after that one is gone must
# not inherit the recorded iterator: Array::Agnostic's `.tail` answered the
# elements of an earlier, dropped `.keys` Seq.
plan 3;

class It does Iterator {
    has $.i = -1;
    method pull-one { $!i < 2 ?? ++$!i !! IterationEnd }
}
sub take-it(Mu $) { 1 }

my @tails;
for ^5 {
    take-it(Seq.new((^9).iterator));
    @tails.push: Seq.new(It.new).tail;
}
is-deeply @tails, [2, 2, 2, 2, 2], 'a later Seq pulls its own iterator';

is Seq.new((^9).iterator).tail, 8, 'a predictive Seq still answers .tail';
is-deeply Seq.new((^9).iterator).tail(3).List, (6, 7, 8), 'and .tail(n)';
