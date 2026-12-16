use Test;

# Both a named iterator and a temporary receiver must reach the same
# Iterator/PredictiveIterator owner rows through the common native entry.
plan 12;

class UserIterator does Iterator {
    method pull-one { IterationEnd }
}

my $it := (1, 2).iterator;
is $it.pull-one, 1, 'named iterator pulls the first value';
is $it.count-only, 1, 'predictive count observes the advanced cursor';
is $it.pull-one, 2, 'named iterator pulls the second value';
ok $it.pull-one =:= IterationEnd, 'named iterator ends';

is (3, 4).iterator.pull-one, 3, 'temporary iterator pulls through CallMethod';
is (5, 6).iterator.count-only, 2, 'temporary predictive iterator counts';
ok (1..*).iterator.is-lazy, 'infinite iterator keeps its laziness';
ok (1, 2).iterator.is-deterministic, 'iterator identity row answers a temporary';
is (1..*).iterator.is-lazy, True, 'a user class composing Iterator does not shadow the built-in row';

my $source := (7, 8, 9).iterator;
my $seq = Seq.new($source);
is-deeply $seq.head(2).List, (7, 8), 'Seq pulls a prefix from the built-in iterator';
is $source.pull-one, 9, 'the Seq advances the original iterator';
ok $source.pull-one =:= IterationEnd, 'the original iterator reaches its end';
