use Test;

# `Seq.elems` on a `Seq.new($iterator)` whose iterator is a user class doing
# `PredictiveIterator` asks its `count-only` once and pulls nothing (#21553).
# Outputs measured against rakudo 2026.11.

plan 7;

my class P does PredictiveIterator {
    has $.n = 0;
    has $.pulled is rw = 0;
    has $.counted is rw = 0;
    method pull-one {
        return IterationEnd if $!n >= 5;
        $!pulled++;
        $!n++
    }
    method count-only { $!counted++; 5 - $!n }
}

{
    my $it = P.new;
    my $s = Seq.new($it);
    is $s.elems, 5, '.elems answers count-only';
    is $it.pulled, 0, '... pulling nothing';
    is $it.counted, 1, '... asking count-only once';
    is $s.List, (0, 1, 2, 3, 4), 'the Seq is still readable afterwards';
}

{
    my $it = P.new;
    $it.pull-one;
    is Seq.new($it).elems, 4, 'count-only counts from the current position';
}

my class Dies does PredictiveIterator {
    method pull-one { IterationEnd }
    method count-only { die "boom" }
}
throws-like { Seq.new(Dies.new).elems }, Exception, message => 'boom',
    'an exception count-only throws reaches the caller';

my class Plain does Iterator {
    has $.n = 0;
    method pull-one { $!n < 3 ?? $!n++ !! IterationEnd }
}
is Seq.new(Plain.new).elems, 3, 'a plain Iterator class is counted by pulling';
