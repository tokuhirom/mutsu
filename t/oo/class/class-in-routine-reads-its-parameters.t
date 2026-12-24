use Test;

# A class declared in a routine reads the routine's parameters, its `@_`
# included, as variables of the scope around it, also once the routine has
# returned (#23158).

plan 20;

sub from-scalar($a) { class { has $.n = $a; has $.m = $a + 1 } }
is from-scalar(3).new.n, 3, 'an attribute initializer reads a scalar parameter';
is from-scalar(3).new.m, 4, '... in an expression';

{
    my $a = 7;
    is from-scalar(1).new.n, 1, '... whatever the constructing scope calls $a';
}

sub from-array(@a) { class { has $.n = @a.elems; has @.all = @a } }
is from-array([1, 2, 3]).new.n, 3, 'an array parameter';
is-deeply from-array([1, 2]).new.all, [1, 2], '... as the whole initializer';

sub from-hash(%h) { class { has $.x = %h<x> } }
is from-hash({ x => 5 }).new.x, 5, 'a hash parameter';

sub slurpy(*@a) { class { has $.n = @a.elems } }
is slurpy(1, 2, 3).new.n, 3, 'a slurpy parameter';

sub named(:$a = 4) { class { has $.n = $a } }
is named().new.n, 4, 'the default of a named parameter';
is named(:a(5)).new.n, 5, '... and an argument';

sub later($a is copy) { my $c = class { has $.n = $a }; $a = 9; $c }
is later(3).new.n, 9, 'a later write to an `is copy` parameter is seen';

sub code(&a) { class { has $.n = a() } }
is code({ 5 }).new.n, 5, 'a code parameter';

sub args-method(*@_) { class { method count { @_.elems }; method at($i) { @_[$i] } } }
{
    my $c = args-method('a', 'b', 'c');
    is $c.count, 3, 'a method reads the `@_` of the routine around its class';
    is $c.at(1), 'b', '... also a method with a signature';
    sub other(*@_) { $c.count }
    is other(1), 3, '... not the `@_` of its caller';
}

sub args-attribute(*@_) { class { has $.second = @_[1] } }
is args-attribute(1, 2).new.second, 2, 'an attribute initializer reads it';

sub implicit { @_; my class C { method count { @_.elems } }; C.count }
is implicit(1, 2), 2, 'the implicit `@_` of a routine that has read it';

sub written(*@_) { my class C { method add { @_.push: 9 } }; C.add; @_ }
is-deeply written(1), [1, 9], 'a write reaches the routine';

throws-like 'class C { method m { @_ } }', Exception,
    message => /'(eg. @_) cannot be used in a method'/,
    'a method has no `@_` of its own';
throws-like 'class C { submethod m { $^a } }', Exception,
    message => /'like submethod m ($a)'/, '... nor a `$^a`';
throws-like 'class C { has $.x = @_[0] }', X::Placeholder::Attribute,
    'an initializer without a routine around it has none';
