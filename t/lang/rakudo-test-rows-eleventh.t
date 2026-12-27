use v6;
use Test;

# Rows of rakudo's own test files (t/02-rakudo) that mutsu answered
# differently (#25133).

plan 11;

subtest 'a method made by BEGIN reaches the attributes when it is called' => {
    plan 2;
    my class C {
        my $m = BEGIN method () { @!l.push(1); @!l };
        has @.l;
        method run() { $m(self) }
    }
    is-deeply C.new.run, [1], 'one object';
    is-deeply C.new(l => [5]).run, [5, 1], 'another object';
}

subtest 'a routine taken by BEGIN closes over the block that runs' => {
    plan 3;
    {
        my $e = 0;
        sub f() { ++$e }
        my $c;
        BEGIN $c = &f.clone;
        $c();
        is $e, 1, 'a clone';
    }
    {
        my $x = 5;
        sub c() { $x }
        my &s = BEGIN { c(); &c };
        $x = 7;
        is s(), 7, 'the routine itself';
    }
    {
        my $e = 0;
        sub g() { ++$e }
        my $c;
        BEGIN $c = &g;
        BEGIN $c = 3;
        is $c, 3, 'a later BEGIN decides';
    }
}

subtest 'EVAL answers what a blockless BEGIN declares' => {
    plan 4;
    is EVAL('BEGIN my int $foo = 5'), 5, 'int';
    is EVAL('BEGIN my str $foo = "a"'), 'a', 'str';
    is EVAL('BEGIN my num $foo = 5e0'), 5e0, 'num';
    is EVAL('BEGIN my $foo = 5'), 5, 'a plain scalar';
}

subtest 'a method of a role is no method of the one class that does it' => {
    plan 3;
    my role R {
        method p() { self.^name.subst(/.* '::'/, '') }
        method !q() { 'q' ~ self.^name.subst(/.* '::'/, '') }
    }
    my class A does R { }
    my class B does R { }
    is A.^find_method('p')(B.new), 'B', '^find_method';
    is A.^find_private_method('q')(B.new), 'qB', '^find_private_method';
    my class D { method p() { 1 } }
    throws-like { D.^find_method('p')(B.new) }, X::TypeCheck, 'a method of a class checks its invocant';
}

subtest 'int-bounds of a range with an end that does Real' => {
    plan 5;
    my class Two does Real { method Bridge() { 2e0 } }
    my class Half does Real { method Bridge() { 2.5e0 } }
    is-deeply Range.new(Two.new, 5).int-bounds, (2, 5), 'the lower end';
    is-deeply (1..Two.new).int-bounds, (1, 2), 'the upper end';
    is-deeply (Two.new^..^Two.new).int-bounds, (3, 1), 'excluded ends';
    my $none = Range.new(Half.new, 5).int-bounds;
    isa-ok $none, Failure, 'no integer';
    $none.so;
    ok Range.new(Two.new, 5).int-bounds(my $from, my $to), 'the form with two containers';
}

subtest 'a trait of a member of a role adds a method to the role' => {
    plan 3;
    multi trait_mod:<is>(Attribute $a, :$got!) {
        $*PACKAGE.^add_method('got-' ~ $a.name.substr(2), method { 'got' });
    }
    multi trait_mod:<is>(Method $m, :$got!) {
        $*PACKAGE.^add_method('got-' ~ $m.name, method { 'got' });
    }
    my role Q { has $.y is got }
    my class D does Q { }
    is D.new.got-y, 'got', 'an attribute trait and a class that does the role';
    is Q.new.got-y, 'got', 'an attribute trait and the role itself';
    my role S { method z() is got { } }
    my class E does S { }
    is E.new.got-z, 'got', 'a method trait';
}

subtest 'a Whatever beside a hyper function and in [xx]' => {
    plan 2;
    sub f($a, $b) { $a - $b }
    is-deeply ((1, 2) »[&f]» *)(5), (-4, -3), '»[&f]» *';
    is-deeply ((* > 1) [xx] *.succ)(1).map({ $_(2) }).List, (True, True), '[xx] with a code object on its left';
}

subtest 'does takes the name of a role' => {
    plan 6;
    for 'my @a does role { method z { 7 } }', 'my $x does role { }', 'class C does role { } { }',
        'class C { has $.x does role { } }' {
        throws-like $_, X::InvalidType, typename => 'role', $_;
    }
    throws-like 'my @a does class { }', X::InvalidType, typename => 'class', 'class';
    my @b;
    @b does role { method z { 7 } };
    is @b.z, 7, 'the operator does takes one';
}

subtest 'the type of a container is a type capture' => {
    plan 4;
    sub s(::T) { my %h is SetHash[T]; %h.^name }
    is s(Int), 'SetHash[Int]', 'SetHash[T]';
    is s(Str), 'SetHash[Str]', 'SetHash[T] of another type';
    sub a(::T) { my @a is Array[T]; @a.^name }
    is a(Int), 'Array[Int]', 'Array[T]';
    my role R[::T] { method m() { my %h is BagHash[T]; %h.^name } }
    is R[Int].new.m, 'BagHash[Int]', 'in a role';
}

subtest 'a native return type unboxes a C pointer' => {
    plan 2;
    use NativeCall;
    my class P is repr('CPointer') { }
    my $p = nativecast(P, Pointer.new(42));
    sub f(--> int) { $p }
    is f(), 42, 'an object of a CPointer class';
    my $q = Pointer.new(43);
    sub g(--> int) { $q }
    is g(), 43, 'a Pointer';
}

is ((1, 2) »+» *)(5), (6, 7), 'an operator there still works';
