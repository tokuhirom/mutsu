use Test;

# `self.DateTime::new` in a subclass's own `new` builds the subclass.
plan 8;

class D is DateTime {
    has $.z = 5;
    method new(|c) { self.DateTime::new(|c) }
}
my $d = D.new(:2024year, :z(7));
isa-ok $d, D, 'DateTime::new of a subclass';
is $d.year, 2024, 'its year';
is $d.z, 7, 'its own attribute';
is D.new('2024-02-03T04:05:06Z').z, 5, 'the default of its own attribute';

class E is Date {
    method new(|c) { self.Date::new(|c) }
}
isa-ok E.new('2024-02-03'), E, 'Date::new of a subclass';
is E.new(2020, 1, 2).day, 2, 'from three numbers';

class F is DateTime { method new(|c) { callsame } }
isa-ok F.new(:2024year), F, 'callsame';
class G is Date { method new(|c) { nextsame } }
isa-ok G.new('2024-02-03'), G, 'nextsame';
