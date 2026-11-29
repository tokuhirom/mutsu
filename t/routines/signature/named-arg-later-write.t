use Test;

plan 7;

sub first(:$x, :$y) { $x }
class Point { has $.x; has $.y }

my $sub-source = 1;
is first(x => $sub-source, y => ($sub-source = 42)), 42,
    'a sub named argument sees a later write to its source';

my $method-source = 1;
is Point.new(x => $method-source, y => ($method-source = 42)).x, 42,
    'a method named argument sees a later write to its source';

my $topic-source = 1;
given $topic-source {
    is Point.new(x => $_, y => ($_ = 42)).x, 42,
        'a named argument from the topic sees a later topic write';
    is first(x => $_, y => ($_ = 43)), 43,
        'a sub named argument from the topic sees a later topic write';
}
is $topic-source, 43, 'topic writes still reach their source';

my $pair-source = 1;
given $pair-source {
    my $pair = key => $_;
    $_ = 42;
    is $pair.value, 42, 'a Pair of the topic aliases its source container';
}

my $indirect-source = 1;
my &change = { $indirect-source = 42 };
is first(x => $indirect-source, y => change()), 42,
    'a later call can write the source before named parameter binding';
