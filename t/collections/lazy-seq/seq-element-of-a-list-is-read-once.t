use Test;

# A comma list holds a Seq without reading it, so the first call that iterates
# the element consumes it, whether the Seq's values were known or not.

plan 10;

my \list = ((1, 2, 3).Seq, 5);
is list[0].list, '1 2 3', 'the first read gives the elements';
throws-like { list[0].list }, X::Seq::Consumed, 'the second finds the Seq consumed';

my @words = "a b".words, "c d".words;
is @words[0].map(*.uc), 'A B', 'an array of Seqs: the first read';
throws-like { @words[0].map(*.uc) }, X::Seq::Consumed, 'and the second';

my \shared = (1, 2).Seq;
my \holder = (shared, 5);
is shared.batch(1).elems, 2, 'putting the Seq in a list leaves it unread';
throws-like { holder[0].list }, X::Seq::Consumed, 'the list holds the same Seq';

my \spent = (1, 2).Seq;
spent.list.sink;
my \late = (spent, 5);
is late.elems, 2, 'a consumed Seq can be put in a list';

for ((1, 2, 3).Seq,) -> $seq {
    is $seq.map(* + 1), '2 3 4', 'a loop variable';
    throws-like { $seq.list }, X::Seq::Consumed, 'is consumed as well';
}

my \shown = ((1, 2, 3).Seq, 5);
shown.gist.sink;
is (shown[0].list, shown[0].list).join('|'), '1 2 3|1 2 3', '.gist caches the elements';
