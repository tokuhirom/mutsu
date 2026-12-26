# What a class body has declared so far is visible to the code the body runs,
# and a class stubbed ahead of its declaration ends up with the declared
# methods, also when the scope registers its types early.
use Test;

plan 14;

my %early = key => 'value';

class Stubbed::Later { ... }

class Uses {
    has Stubbed::Later $.other;
    method make() { Stubbed::Later.new(:n(3)) }
}

class Stubbed::Later {
    has Int $.n;
    has $!hidden = 7;
    method double() { $!n * 2 }
    multi method pick(Int $x) { "int $x" }
    multi method pick(Str $x) { "str $x" }
    method hidden() { $!hidden }
}

is Uses.new.make.double, 6, 'a stubbed class has its declared method';
is Stubbed::Later.new.pick(1), 'int 1', '... its first multi candidate';
is Stubbed::Later.new.pick('a'), 'str a', '... and the second';
is Stubbed::Later.new.hidden, 7, '... and its private attribute';
is Stubbed::Later.^methods(:local).map(*.name).grep('double').elems, 1,
    'the method is declared once';

my @seen;
my @noted;
class Body {
    has $.first;
    method one() { 1 }
    @seen.push: Body.^methods(:local).map(*.name).grep(<one two>.any).sort.join(',');
    has $.second = 'two';
    method two() { 2 }
    @seen.push: Body.^methods(:local).map(*.name).grep('one').elems;
    our $counter = 5;
    method counter() { $counter }
}
is @seen[0], 'one,two', 'a body statement sees the methods of the class';
is @seen[1], 1, '... each once';
is Body.new(:first(1)).second, 'two', 'an attribute between methods keeps its default';
is Body.counter, 5, 'a method reads a body variable declared above it';

role Doubler { method twice() { self.value * 2 } }
class Composed {
    has $.value is rw;
    also does Doubler;
    method set($v) { $!value = $v; self }
    has $.delegate handles <uc> = 'abc';
    method inner() handles <lc> { 'XyZ' }
}
is Composed.new.set(4).twice, 8, 'a role composed between declarations';
is Composed.new.uc, 'ABC', 'a delegating attribute';
is Composed.new.lc, 'xyz', 'a delegating method';

multi sub trait_mod:<is>(Method $m, :$noted!) { @noted.push: "noted {$m.name}" }
class Traited {
    method plain() { 1 }
    method marked() is noted { 2 }
    has $.after = 3;
}
is @noted[0], 'noted marked', 'a user trait on a method runs';
is Traited.new.after, 3, '... and the attribute after it is there';
