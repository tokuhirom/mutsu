use Test;

plan 30;

# A sub with parameters whose return type names nothing an activation binds
# takes the positional-light or named-light call path and checks its result
# through the routine's return-spec cache (ADR-21102 §2.5). Each case runs
# in a loop, so the later calls take the cached light path.

class Foo { }
class Bar is Foo { }
subset Small of Int where * < 10;
enum Colour <red green>;

sub pos-pass($x --> Foo) { $x }
is (pos-pass(Foo.new).^name for ^3).join(','), 'Foo,Foo,Foo', 'positional: an instance passes';
is (pos-pass(Bar.new).^name for ^3).join(','), 'Bar,Bar,Bar', 'positional: a subclass instance passes';
is (pos-pass(Foo).^name for ^3).join(','), 'Foo,Foo,Foo', 'positional: the type object passes';
ok (pos-pass(Nil) for ^3).all === Nil, 'positional: Nil passes';
for ^2 {
    throws-like { pos-pass(42) }, X::TypeCheck::Return, 'positional: a mismatch fails';
}

sub pos-ret($x --> Foo) { return $x if $x ~~ Int; Foo.new }
is (pos-ret('a').^name for ^3).join(','), 'Foo,Foo,Foo', 'positional: a natural completion passes';
for ^2 {
    throws-like { pos-ret(7) }, X::TypeCheck::Return, 'positional: an explicit return mismatch fails';
}

sub pos-fail($x --> Foo) { fail "nope $x" }
ok (pos-fail(1) for ^3).all ~~ Failure, 'positional: a fail passes its Failure';

sub pos-arr($n --> Array[Int]) { my Int @a = ^$n; @a }
is (pos-arr(2).join('-') for ^3).join(','), '0-1,0-1,0-1', 'positional: a parameterized type passes';
for ^2 {
    throws-like { pos-arr-bad(2) }, X::TypeCheck::Return, 'positional: a parameterized mismatch fails';
}
sub pos-arr-bad($n --> Array[Int]) { [^$n] }

sub pos-subset($x --> Small) { $x }
is (pos-subset(3) for ^3).join(','), '3,3,3', 'positional: a subset passes';
for ^2 {
    throws-like { pos-subset(30) }, X::TypeCheck::Return, 'positional: a subset mismatch fails';
}

sub pos-enum($x --> Colour) { $x }
is (pos-enum(green) for ^3).join(','), 'green,green,green', 'positional: an enum type passes';

sub pos-definite($x --> Nil) { $x }
ok (pos-definite(5) for ^3).all === Nil, 'positional: a definite spec yields its value';

my $fetches = 0;
sub pos-proxy($x --> Foo) {
    Proxy.new(FETCH => method () { $fetches++; $x }, STORE => method ($) { })
}
my @got = pos-proxy(Foo.new) for ^3;
is $fetches, 3, 'positional: a returned Proxy is FETCHed once per call';

sub pos-readonly($x --> Foo) { $x }
my $obj = Foo.new;
for ^2 {
    throws-like { pos-readonly($obj) = 1 }, Exception,
        'positional: a returned parameter is not writable';
}

sub named-pass(:$x --> Foo) { $x }
is (named-pass(x => Foo.new).^name for ^3).join(','), 'Foo,Foo,Foo', 'named: an instance passes';
for ^2 {
    throws-like { named-pass(x => 42) }, X::TypeCheck::Return, 'named: a mismatch fails';
}

sub mixed-pass($a, :$x = Foo.new --> Foo) { $a ?? $x !! 42 }
is (mixed-pass(1).^name for ^3).join(','), 'Foo,Foo,Foo', 'mixed: a default passes';
for ^2 {
    throws-like { mixed-pass(0) }, X::TypeCheck::Return, 'mixed: a mismatch fails';
}

module M {
    class C { }
    our sub make($n --> C) { C.new }
    our sub many { (make($_).^name for ^3).join(',') }
}
is M::many(), 'M::C,M::C,M::C', 'a package sub resolves its type in its package';

multi mm(Int $x --> Foo) { Foo.new }
multi mm(Str $x --> Foo) { 42 }
is (mm(1).^name for ^3).join(','), 'Foo,Foo,Foo', 'a multi candidate passes';
throws-like { mm('a') }, X::TypeCheck::Return, 'another multi candidate fails';
