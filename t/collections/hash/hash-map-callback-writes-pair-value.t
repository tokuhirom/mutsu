use v6;
use Test;

# `%h.map`/`.grep`/`.first` give the callback Pairs that hold the hash's own
# element containers: assigning `.value` writes the hash (#21876).

plan 8;

my %m = a => 1, b => 2;
%m.map({ .value = 9 });
is-deeply %m, {a => 9, b => 9}, 'map writes through .value';

my $map = 'map';
%m."$map"({ .value = 4 }).sink;
is-deeply %m, {a => 4, b => 4}, 'runtime method names keep the element containers';

my %n;
%n{<x y>} = '' xx *;
%n.map({ .value = 'z' if .key eq 'x' });
is-deeply %n, {x => 'z', y => ''}, 'a conditional write in map';

my %g = a => 1;
%g.grep({ .value = 7 });
is %g<a>, 7, 'grep writes through .value';
%g.first({ .value = 8 });
is %g<a>, 8, 'first writes through .value';

my %r = a => 1, b => 2;
is-deeply %r.map(*.value).sort.List, (1, 2), 'a reading map still answers the values';
is-deeply %r.grep(*.value > 1).List, (:b(2),), 'a reading grep still answers the pairs';
is %r.first(*.value == 2).key, 'b', 'a reading first still answers the pair';
