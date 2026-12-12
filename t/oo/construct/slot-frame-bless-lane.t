use Test;

# `self.bless` with no arguments inside a class method runs warm on the
# bless lane once the method takes the slot frame. Each case calls the
# method many times from one site, so the warm replay is what is checked.

plan 8;

class Plain {
    has $.x = 5;
    method make() { self.bless }
}
my @p = (^20).map({ Plain.make });
is @p.map(*.x).unique.join, '5', 'a blessed object gets its attribute default every time';
is @p.map(*.WHICH).unique.elems, 20, 'every call builds a distinct object';

class WithBuild {
    has $.n;
    my $builds = 0;
    submethod BUILD() { $!n = ++$builds }
    method make() { self.bless }
    method builds() { $builds }
}
my @b = (^15).map({ WithBuild.make });
is @b.map(*.n).join(','), (1..15).join(','), 'BUILD runs on every warm bless';
is WithBuild.builds, 15, 'and runs exactly once per object';

class WithTweak {
    has $.v = 1;
    submethod TWEAK() { $!v *= 10 }
    method make() { self.bless }
}
is (^10).map({ WithTweak.make.v }).unique.join, '10', 'TWEAK runs on every warm bless';

class Base {
    has $.tag = 'base';
    method make() { self.bless }
}
class Derived is Base {
    has $.extra = 'more';
}
my @mixed;
for ^10 { @mixed.push: Base.make; @mixed.push: Derived.make }
is @mixed.map(*.^name).join(','), (('Base', 'Derived') xx 10).flat.join(','),
    'a subclass type object blesses its own class from the same site';
is @mixed.grep(Derived).map(*.extra).unique.join, 'more', 'with its own attribute defaults';

class CustomBless {
    has $.via = 'default';
    method bless(*%h) { callwith(:via<custom>) }
    method make() { self.bless }
}
is (^10).map({ CustomBless.make.via }).unique.join, 'custom', 'a user bless override still runs';
