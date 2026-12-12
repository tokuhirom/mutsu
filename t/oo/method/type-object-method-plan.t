use Test;

# A method called on a class's type object (`C.make(...)`) takes the
# planned method frame a call on an instance takes. Every one of these
# calls runs warm (from the same call site, many times), so each assertion
# checks what the planned replay answers, not only the first full dispatch.

plan 14;

class Maker {
    has $.text;
    method make(Str $s) { self.bless(text => $s) }
    method twice($n) { $n * 2 }
    method who() { self.^name ~ (self.defined ?? ':D' !! ':U') }
    method only-defined(Maker:D:) { 'defined' }
    method only-type(Maker:U:) { 'type' }
    method read-attr() { $!text }
}

my @made = (^30).map({ Maker.make("t$_") });
is @made.map(*.text).join(','), (^30).map({ "t$_" }).join(','),
    'a class method that blesses builds a new object per call';
is (^30).map({ Maker.twice($_) }).sum, 870, 'a type-object call returns its value every time';
is (^10).map({ Maker.who }).unique.join, 'Maker:U', 'self is the type object in a type-object call';
is (^10).map({ Maker.new.who }).unique.join, 'Maker:D', 'and the instance in an instance call';

my @type = (^10).map({ Maker.only-type });
is @type.unique.join, 'type', 'a :U invocant method runs on the type object';
my $died = 0;
for ^10 { try { Maker.only-defined; CATCH { default { $died++ } } } }
is $died, 10, 'a :D invocant method refuses the type object on every call';
is (^10).map({ Maker.new.only-defined }).unique.join, 'defined', 'and accepts an instance';

my $attr-died = 0;
for ^10 { try { Maker.read-attr; CATCH { default { $attr-died++ } } } }
is $attr-died, 10, 'an attribute read in a type-object call throws on every call';

class Sub is Maker {
    method twice($n) { $n * 3 }
}
my @mixed;
for ^10 { @mixed.push: Maker.twice(1); @mixed.push: Sub.twice(1) }
is @mixed.join, '23' x 10, 'a subclass type object takes its own override from the same site';

class Counter {
    my $count = 0;
    method bump() { ++$count }
    method count() { $count }
}
Counter.bump for ^25;
is Counter.count, 25, 'a class method updates a class-scoped lexical on every call';

class Typed {
    method take(Int $x) { "Int $x" }
}
is (^5).map({ Typed.take($_) }).join(','), 'Int 0,Int 1,Int 2,Int 3,Int 4',
    'a typed parameter binds on every type-object call';
throws-like { Typed.take('x') }, X::TypeCheck::Binding,
    'a type-check failure still raises after the site is warm';

class Defaults {
    method greet($name = 'world') { "hello $name" }
}
is (^3).map({ Defaults.greet }).join(','), 'hello world,hello world,hello world',
    'an optional parameter defaults on a type-object call';
is Defaults.greet('you'), 'hello you', 'and binds a passed argument';
