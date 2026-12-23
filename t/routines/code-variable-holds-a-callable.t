use Test;

# A `&` variable or attribute without a type holds a Callable (#23303).

plan 48;

my $five = 5;
sub nothing { Nil }

# Assignment.
throws-like { my &f = $five }, X::TypeCheck::Assignment,
    expected => Callable, got => 5, symbol => '&f', 'my &f = 5';
throws-like { my &f = 5; 1 }, X::TypeCheck::Assignment, '... a literal';
throws-like { my &f; &f = $five }, X::TypeCheck::Assignment, 'a later assignment';
throws-like { my &f = {3}; my $c = { &f = $five }; $c() }, X::TypeCheck::Assignment,
    '... from a closure';
throws-like { my &f; &f //= $five }, X::TypeCheck::Assignment, '... with //=';
throws-like { my &f; (&f = $five) }, X::TypeCheck::Assignment, '... as an expression';
throws-like { my $x = (my &f = $five) }, X::TypeCheck::Assignment,
    'a declaration as an expression';
throws-like { our &c23303 = $five }, X::TypeCheck::Assignment, 'our';
throws-like { state &f = $five }, X::TypeCheck::Assignment, 'state';
throws-like { my (&f) = $five }, X::TypeCheck::Assignment, 'my (&f)';
throws-like { my (&f, $x) = $five, 6 }, X::TypeCheck::Assignment, '... with another name';
throws-like { my &f = Any }, X::TypeCheck::Assignment, 'the type object Any';
throws-like { my &f = Int }, X::TypeCheck::Assignment, 'the type object Int';
throws-like { my &f = ({1}, {2}) }, X::TypeCheck::Assignment, 'a list of blocks';
throws-like { my &infix:<foo23303> = $five }, X::TypeCheck::Assignment, 'an operator';
throws-like { EVAL 'constant &f = 5' }, X::Comp::TypeCheck, 'a constant';

# Binding.
throws-like { my &f := $five }, X::TypeCheck::Binding, 'my &f := 5';
throws-like { my &f; &f := $five }, X::TypeCheck::Binding, 'a later bind';
throws-like { my &f := Nil }, X::TypeCheck::Binding, 'Nil';

# Nil resets the variable.
{
    my &f = Nil;
    is-deeply &f, Callable, 'my &f = Nil';
    my &g = nothing;
    is-deeply &g, Callable, '... a Nil that a call returns';
    &g = {3};
    &g = Nil;
    is-deeply &g, Callable, '... a later assignment';
    my (&h, &i) = {1};
    is h(), 1, 'my (&h, &i) = {1}';
    is-deeply &i, Callable, '... leaves the second one unset';
    my &j is default({7}) = Nil;
    is j(), 7, 'the default is used';
}

# What a `&` variable takes.
{
    my &f = {1};
    is f(), 1, 'a block';
    &f = &nothing;
    is-deeply f(), Nil, 'a routine';
    &f = * + 1;
    is f(3), 4, 'a WhateverCode';
    &f = &infix:<+>;
    is f(1, 2), 3, 'an operator';
    &f = Sub;
    is-deeply &f, Sub, 'the type object of a Callable';
    &f = 5 but Callable;
    is &f.Int, 5, 'an object that does Callable';
    my &r = /a/;
    ok "a" ~~ &r, 'a Regex';
    my @subs = {1}, {2};
    my &e = @subs[1];
    is e(), 2, 'an element';
    my &p = Proxy.new(FETCH => method { sub { 7 } }, STORE => method ($) { });
    is p(), 7, 'a Proxy';
}

# Attributes.
{
    my class A {
        has &.f is rw;
        has &!g;
        method set($v) { &!g = $v; &!g }
    }
    throws-like { A.new(f => $five) }, X::TypeCheck::Assignment,
        symbol => '&!f', 'a constructor argument';
    throws-like { my class B { has &.f = $five }; B.new }, X::TypeCheck::Assignment, 'a default';
    throws-like { my class C { has &.f = 5 }; C.new }, X::TypeCheck::Assignment, 'a literal default';
    my $a = A.new(f => {3});
    is $a.f.(), 3, 'a block is taken';
    throws-like { $a.f = $five }, X::TypeCheck::Assignment, 'the accessor';
    $a.f = {4};
    is $a.f.(), 4, '... with a block';
    throws-like { $a.set($five) }, X::TypeCheck::Assignment, 'an assignment in a method';
    is $a.set({6}).(), 6, '... with a block';
    is-deeply $a.set(Nil), Callable, '... with Nil';
}

# A loop's `&` parameter is bound when the body is entered: the value that ends
# the loop needs to be no Callable.
{
    my @handlers = { 1 }, { 2 };
    my @seen;
    while @handlers.shift -> &handler { @seen.push(handler()) }
    is-deeply @seen, [1, 2], 'while ... -> &x ends at the Failure of an empty array';
    my @values = 5, 0;
    throws-like { while @values.shift -> &x { } }, X::TypeCheck::Binding, 'and refuses a true value';
}

# A stash entry is no `&` container.
{
    OUR::<&number> := 42;
    is OUR::<&number>, 42, 'binding a stash entry';
    OUR::<&other> = 43;
    is OUR::<&other>, 43, 'assigning one';
}

# A LAST phaser with aggregates declared after `last`.
{
    my $found;
    for 1..3 -> $i {
        last if $i == 2;
        my %h = a => $i;
        LAST { $found = %h.raku }
    }
    is $found, '{}', 'an aggregate declared after `last` is empty in LAST';
}
