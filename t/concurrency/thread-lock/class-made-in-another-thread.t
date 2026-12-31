use Test;

# A class one thread declares or composes while the program runs is a class of
# the program for every other thread too.

plan 16;

sub in-thread(&code) { my $r; my $t = Thread.start({ $r = code() }); $t.finish; $r }

my $o = in-thread { EVAL 'class Made::There { has $.a; method m { "m" } }; Made::There.new(:a(1), :b(2))' };
is $o.a, 1, 'an attribute of the class';
is $o.m, 'm', 'a method of the class';
throws-like { $o.b }, X::Method::NotFound, 'an argument that is no attribute is not an accessor';
throws-like { $o.nothing }, X::Method::NotFound, 'nor is any other name';
is $o.clone(:a(5)).a, 5, 'a clone with a changed attribute';
is $o.item.a, 1, '.item';
ok $o.so, '.so';

my $sum = in-thread { EVAL 'class Made::Num { has $.n; method Numeric { $!n }; method Str { "n$!n" } }; Made::Num.new(n => 4)' };
is $sum + 1, 5, 'an own .Numeric';
is ~$sum, 'n4', 'an own .Str';

# A type composed by mixing in.
role Named { method name-it { "named {self.n}" } }
class Plain { has $.n; method twice { $.n * 2 } }
my $mixed = in-thread { Plain.new(:n(3)) but Named };
is (^4).map({ $mixed.name-it }).unique.join('|'), 'named 3', 'a method of the role, again and again';
is (^4).map({ $mixed.twice }).unique.join('|'), '6', 'and one of the class';
throws-like { $mixed.nothing }, X::Method::NotFound, 'an unknown method';

# Over a type the program did not declare, the mixin is not its class either.
my $int = in-thread { 5 but Named };
is $int + 1, 6, 'a mixin over Int is a number';
is $int.succ, 6, 'with the methods of Int';

# Two threads with their own classes, each used by the other.
my @made = await (^4).map: -> $i {
    start { EVAL "class Own$i \{ has \$.v = $i; method id \{ 'own' ~ \$!v \} \}; Own$i.new" }
};
is @made.map(*.id).join(','), 'own0,own1,own2,own3', 'a class from each of several tasks';
my @back = await @made.map: -> $m { start { (^3).map({ $m.id }).unique.join } };
is @back.join(','), 'own0,own1,own2,own3', 'used by other tasks in turn';
