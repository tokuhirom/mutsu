use Test;
plan 10;

my @events;
multi trait_mod:<is>(Mu:U $role, :$observe!) {
    my $methods = $role.^methods(:local).map(*.name).sort.join(',');
    my $attrs = $role.^attributes.map(*.name).sort.join(',');
    @events.push: "$observe/$methods/$attrs";
}
multi trait_mod:<is>(Method $m, :$record!) { @events.push: $m.name }

role R is observe {
    has $.a;
    method first is record { 1 }
    also is observe(2);
    method second { 2 }
    also is observe;
    method third { 3 }
}
my $during = BEGIN @events.join('|');
is $during, 'True//|first|2/first/$!a|True/first,second/$!a',
    'each trait sees just the preceding role declarations';
is R.^methods(:local).map(*.name).sort.join(','), 'first,second,third',
    'reflection after the declaration sees the complete role';
class C does R { }
is C.new(a => 10).a, 10, 'the role still composes its attribute';
is C.new.third, 3, 'the role still composes the last method';

role P[::T] is observe(3) { method item-type { T } }
is @events[4], '3//', 'a parameterized role starts with an empty candidate';
role Mixed is observe is observe(4) is observe { method late {} }
is @events.tail(3).join('|'), 'True//|4//|True//', 'bare and argument traits interleave';
is @events.elems, 8, 'each trait ran once';

role Marker[$x] { method label { $x } }
multi trait_mod:<is>(Mu:U $c, :$mark!) { $c.HOW does Marker[$mark] }
role S[Int] is mark('one') { }
role S[Str] is mark('two') { }
is S.^candidates[0].HOW.label, 'one', 'the first candidate keeps its own HOW mixin';
is S.^candidates[1].HOW.label, 'two', 'the second candidate has a distinct HOW';
dies-ok { S.HOW.label }, 'the group does not acquire a candidate mixin';
