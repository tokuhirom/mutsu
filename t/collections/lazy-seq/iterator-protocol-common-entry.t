use Test;

# Both a named iterator and a temporary receiver must reach the same
# Iterator/PredictiveIterator owner rows through the common native entry.
plan 9;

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
