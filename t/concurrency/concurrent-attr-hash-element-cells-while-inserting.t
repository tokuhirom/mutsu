use Test;

# #22040: `%!h.map` / `.grep` / `.first` hand the callback Pairs that hold each
# element's own container (#21876), and `for %!h` does the same. Building those
# containers walked the backing map with nothing held while other threads
# inserted into it: SIGSEGV, a huge allocation or "capacity overflow" in a few
# runs out of a hundred (release build, under load). The walk now holds the
# container's stripe, as the writers do. This pins mutsu's memory safety, not a
# Raku result: the answer need only be a possible one.

plan 5;

my @words = (('a'..'z').list, (('a'..'z') X~ ('a'..'z')).list).flat.list;   # 702 keys

sub hammer(&body) {
    await (^3).map: { start { my $end = now + 0.6; while now < $end { body() } } };
}

class Mapper  { has %!h; method go { %!h{@words.pick} = 1; %!h.map({ .key }).elems } }
class Grepper { has %!h; method go { %!h{@words.pick} = 1; %!h.grep({ .value }).elems } }
class Firster { has %!h; method go { %!h{@words.pick} = 1; %!h.first({ .key eq 'zz' }) ?? 1 !! 1 } }
class Looper  { has %!h; method go { %!h{@words.pick} = 1; my $n = 0; for %!h { $n++ }; $n } }

for (Mapper, '.map'), (Grepper, '.grep'), (Firster, '.first'), (Looper, 'for') -> ($class, $name) {
    my $o = $class.new;
    my $max = 0;
    hammer({ $max max= $o.go });
    ok $max > 0, "$name over a hash three threads insert into does not crash";
}

# Single-threaded semantics are untouched: the callback's Pair still writes
# the hash.
my %h = a => 1, b => 2;
%h.map({ .value = 10 });
is-deeply %h, { a => 10, b => 10 }, '.map still hands out the elements\' own containers';
