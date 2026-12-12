use Test;

# A class that declares its own `hyper` / `race` methods gets them called,
# with or without arguments, on the type object and on an instance
# (ParaSeq's `ParaSeq.hyper(iterable, ...)`, #21422). The built-in
# `.hyper(:batch, :degree)` wrap only answers when nothing shadows it.

plan 9;

class Q {
    method hyper(\iterable, $batch?) { "hyper:" ~ iterable.elems ~ ":" ~ ($batch // '-') }
    method race($a)                  { "race:$a" }
}

is Q.hyper((1, 2, 3)),        'hyper:3:-', 'type object .hyper with a positional';
is Q.hyper((1, 2), 7),        'hyper:2:7', 'type object .hyper with two positionals';
is Q.new.hyper((1,)),         'hyper:1:-', 'instance .hyper with a positional';
is Q.race(5),                 'race:5',    'type object .race with a positional';
my $q = Q.new;
is $q.race(6),                'race:6',    'instance in a variable .race';

proto sub hz(|) {*}
multi sub hz(List:D $list, $size?) { Q.hyper($list, $size) }
my @list = (^4).List;
is @list.&hz(2), 'hyper:4:2', 'called from a multi sub through .&';

# The built-in wrap still answers for built-in receivers.
my $h = (1..10).hyper(:batch(2), :degree(3));
isa-ok $h, HyperSeq, '.hyper(:batch) on a Range is still a HyperSeq';
is $h.configuration.batch, 2, 'its batch is remembered';
isa-ok (1..10).race(:batch(2)), RaceSeq, '.race(:batch) on a Range is still a RaceSeq';
