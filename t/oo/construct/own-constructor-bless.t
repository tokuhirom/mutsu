use Test;

# A class's own `new` that ends in `self.bless(...)`, called often enough for
# the call to be remembered: it stays the same construction.

plan 37;

class Point {
    has $.x;
    has $.y = 0;
    method new($x, :$y = 5) { self.bless(:$x, :$y) }
    method at($x) { self.bless(:$x) }
    method fixed() { self.bless(x => 1, y => 2) }
    method empty() { self.bless }
}
class Point3 is Point { has $.z = 'z' }

for 1 .. 3 -> $i {
    my $p = Point.new($i);
    is "{$p.x} {$p.y}", "$i 5", "new ($i)";
    is Point.at($i).y, 0, "a second constructor ($i)";
    is Point.fixed.raku, 'Point.new(x => 1, y => 2)', "constant arguments ($i)";
    nok Point.empty.x.defined, "no arguments ($i)";
    my $q = Point3.new($i, y => 7);
    is "{$q.^name} {$q.x} {$q.y} {$q.z}", "Point3 $i 7 z", "a subclass ($i)";
    is $p.at($i + 1).x, $i + 1, "on an object ($i)";
}

# The object holds the value, not the caller's variable.
my $value = 10;
my $p = Point.at($value);
$value = 11;
is $p.x, 10, 'a later change of the variable does not show';
my @list = 1, 2;
is-deeply Point.at(@list).x, [1, 2], 'an array argument';
is Point.at(1 | 2).x.^name, 'Junction', 'a junction argument';
nok Point.at(Nil).x.defined, 'Nil';

# Types are still checked.
class Typed { has Int $.n is required; method new($n) { self.bless(:$n) } }
is Typed.new($_).n, $_, "a typed attribute ($_)" for 1, 2;
throws-like { Typed.new('x') }, X::TypeCheck, 'the wrong type dies';
is Typed.new(3).n, 3, 'and the next construction is fine';
class Missing { has $.n is required; method new($m) { self.bless(:$m) } }
throws-like { Missing.new(1) }, X::Attribute::Required, 'a required attribute that is not given';

# BUILD and TWEAK run once per object.
my @log;
class Phases {
    has $.n;
    submethod BUILD(:$n) { $!n = $n * 2 }
    submethod TWEAK(:$n) { @log.push("$n $!n") }
    method new($n) { self.bless(:$n) }
}
Phases.new($_) for 1 .. 3;
is @log, '1 2 2 4 3 6', 'BUILD and TWEAK see the arguments';

# A `bless` of the class's own.
class OwnBless {
    has $.n;
    method bless(*%args) { nextwith(n => %args<n> + 100) }
    method new($n) { self.bless(:$n) }
}
is OwnBless.new($_).n, $_ + 100, "its own bless runs ($_)" for 1, 2;

# `new` as an ordinary method: other candidates, other results.
class Many {
    has $.n;
    multi method new(Int $n) { self.bless(:$n) }
    multi method new(Str $n) { self.bless(n => $n.uc) }
}
is (Many.new(1), Many.new('a'), Many.new(2), Many.new('b')).map(*.n), '1 A 2 B', 'multi constructors';
class Cached {
    has $.n;
    my %seen;
    method new($n) { %seen{$n} //= self.bless(:$n) }
}
ok Cached.new(1) === Cached.new(1), 'a constructor that returns an old object';
nok Cached.new(1) === Cached.new(2), 'or a new one';
class Named { has $.n; method new(:$n = 4) { self.bless(:$n) } }
is (Named.new(n => $_).n for 1 .. 3), '1 2 3', 'named arguments';
is Named.new.n, 4, 'a default';
class Around { has $.n; method new($n) { my $o = self.bless(:$n); $o.n; $o } }
is (Around.new($_).n for 1 .. 3), '1 2 3', 'more statements';
class Counted { my $.made = 0; has $.n; method new($n) { $.made++; self.bless(:$n) } }
Counted.new($_) for 1 .. 4;
is Counted.made, 4, 'a class attribute is changed each time';
