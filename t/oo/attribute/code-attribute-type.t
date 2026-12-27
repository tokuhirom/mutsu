use Test;

# The type of a `&` attribute is the return type of the code it holds:
# `has Int &.x` holds a `Callable[Int]` (#24990).
plan 17;

my &int = sub (--> Int) { 4 };
my &str = sub (--> Str) { "a" };

{
    my class A { has Int &.x is rw; method set(&c) { &!x = &c; &!x() } }
    is A.new(x => &int).x.(), 4, 'the constructor takes code of the type';
    throws-like { A.new(x => { 4 }) }, X::TypeCheck::Assignment,
        message => /'expected Callable[Int] but got Block'/, '... and no untyped block';
    is A.new.set(&int), 4, 'a store into &!x takes code of the type';
    throws-like { A.new.set({ 4 }) }, X::TypeCheck::Assignment,
        message => /'&!x; expected Callable[Int] but got Block'/, '... and no untyped block';
    throws-like { A.new.set(&str) }, X::TypeCheck::Assignment, '... nor code of another type';
    my $a = A.new;
    is $a.x.raku, 'Callable[Int]', 'an unset attribute holds its type object';
    $a.x = &int;
    is $a.x.(), 4, 'the accessor stores code of the type';
    throws-like { $a.x = &str }, X::TypeCheck::Assignment, '... and refuses another';
    is $a.x.(), 4, '... and keeps what it held';
}
{
    my class A { has Cool &.x is rw = sub (--> Int) { 5 } }
    is A.new.x.(), 5, 'a default returning a narrower type';
}
{
    my class A { has Int:D &.x = sub (--> Int:D) { 6 } }
    is A.new.x.(), 6, 'a type with a smiley';
}
{
    my role R[::T] { has T &.x is rw }
    my class A does R[Int] { }
    my $a = A.new;
    $a.x = &int;
    is $a.x.(), 4, "a role's type parameter";
    throws-like { $a.x = &str }, X::TypeCheck::Assignment, '... is checked';
}
{
    my class A { has &!x; method set($c) { &!x = $c; &!x() } }
    is A.new.set({ 3 }), 3, 'an untyped attribute takes any code';
    throws-like { A.new.set(4) }, X::TypeCheck::Assignment, '... and only code';
}
{
    my class A { my &.c = { 7 }; my Int &.d = sub (--> Int) { 8 } }
    is A.c.(), 7, 'my &.c declares a class-level attribute';
    is A.d.(), 8, '... with a type too';
}
