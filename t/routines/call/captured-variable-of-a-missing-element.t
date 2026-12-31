use Test;

# A variable bound to an element that does not exist yet, written by a routine
# or a block that captured the variable: the write makes the element, and the
# variable, the element and every later write share one container.

plan 42;

{
    my %h; my $x := %h<k>;
    sub s { $x<a> = 5; $x<b> = 6 }
    s(); s();
    is-deeply %h, %(k => {a => 5, b => 6}), 'elements of it, from a sub';
    is-deeply $x, {a => 5, b => 6}, '... seen by the variable';
}
{
    my %h; my $x := %h<k>;
    sub s { $x[1] = 5 }
    s();
    is-deeply %h<k>[1], 5, 'an index';
}
{
    my @a; my $x := @a[2];
    sub s { $x[1] = 5 }
    s();
    is-deeply @a[2][1], 5, 'below a missing array element';
}
{
    my %h; my $x := %h<k>;
    sub s { $x<a><b> = 5 }
    s();
    is-deeply %h, %(k => {a => {b => 5}}), 'two levels';
}
{
    my %h; my $x := %h<k>;
    sub s { $x<a b> = 5, 6 }
    s();
    is-deeply %h, %(k => {a => 5, b => 6}), 'a slice';
}
{
    my %h; my $x := %h<k>;
    sub s { $x<a>++; $x<b> //= 5; push $x<c>, 5; $x<d>.push: 6 }
    s();
    is-deeply %h, %(k => {a => 1, b => 5, c => [5], d => [6]}), '++, //=, push and .push';
}
{
    my %h; my $x := %h<k>;
    sub s { $x<a> := 5 }
    s();
    is-deeply %h, %(k => {a => 5}), 'a bind';
}
{
    my %h; my $x := %h<k>;
    sub s { $x++ }
    s(); s();
    is-deeply %h, %(k => 2), '++ of the variable';
    is $x, 2, '... seen by it';
}
{
    my %h; my $x := %h<k>;
    sub s { ++$x }
    s();
    is-deeply %h, %(k => 1), 'prefix ++';
}
{
    my %h; my $x := %h<k>;
    sub s { $x += 5 }
    s(); s();
    is-deeply %h, %(k => 10), '+=';
}
{
    my %h; my $x := %h<k>;
    sub s { $x //= 5 }
    s();
    is-deeply %h, %(k => 5), '//=';
}
{
    my %h; my $x := %h<k>;
    sub s { $x = {a => 1}; $x<b> = 2 }
    s();
    is-deeply %h, %(k => {a => 1, b => 2}), 'a hash, then an element of it';
    is-deeply $x, {a => 1, b => 2}, '... seen by the variable';
}
{
    my %h; my $x := %h<k>;
    sub s { $x = [1]; $x.push(2); $x[2] = 3 }
    s();
    is-deeply %h, %(k => [1, 2, 3]), 'an array, then elements of it';
}
{
    my %h; my $x := %h<k>;
    my &c = { $x = {a => 1}; $x<b> = 2 };
    c();
    is-deeply %h, %(k => {a => 1, b => 2}), 'in a closure';
}
{
    my %h;
    sub outer { my $x := %h<k>; sub inner { $x = {a => 1}; $x<b> = 2 }; inner(); $x }
    is-deeply outer(), {a => 1, b => 2}, 'in a nested sub';
    is-deeply %h, %(k => {a => 1, b => 2}), '... and in the hash';
}
{
    my %h; my $held := %h<k>;
    my class A { method m { $held<a> = 1; $held<b> = 2 }; method n { $held<a>++ } }
    A.m; A.n;
    is-deeply %h, %(k => {a => 2, b => 2}), 'in methods';
}
{
    my %h; my $x := %h<k>;
    my &first = { $x<a> = 1; $x<b> = 2 };
    my &step = { $x<a>++; $x<c><d> = 3; $x{"e"} //= 4 };
    my &drop = { $x<b>:delete };
    first(); step(); drop();
    is-deeply %h, %(k => {a => 2, c => {d => 3}, e => 4}), 'in closures that run in turn';
}
{
    my Int %h; my $x := %h<k>;
    sub s($v) { $x = $v }
    dies-ok { s("a") }, 'the element type is checked';
    is-deeply %h.elems, 0, '... and nothing is made';
    sub t { $x++ }
    t();
    is-deeply %h<k>, 1, '... but a value of the type is stored';
}
{
    my %h; my $x := %h<k>; my $z = 3;
    sub s { $x := $z; $x = 5 }
    s();
    is-deeply %h, %(), 'a rebind leaves the element alone';
    is $z, 5, '... and writes the other variable';
}
{
    my %h; my $x := %h<k>;
    sub s { %h<k><a> = 3; $x<b> = 1 }
    s();
    ok %h<k><b> == 1, 'an element made by another way first';
}
{
    my %h; my $x := %h<k>;
    sub s { $x<b> = 1 }
    s(); %h<k> = 5;
    is $x, 5, 'a store into the element is seen by the variable';
    $x = 6;
    is-deeply %h, %(k => 6), 'and the other way round';
}
{
    my %h; my $x := %h<k>;
    sub inc($v is rw) { $v++ }
    my &f = -> $k { inc $x{$k} };
    f("p"); f("p");
    is-deeply %h, %(k => {p => 2}), 'an is rw argument, twice';
}

# The assignment is the last statement of a sub with a parameter.
{
    my %h;
    my $x := %h<k>;
    sub store($v) { $x = $v }
    store 1;
    is-deeply %h, {k => 1}, 'an assignment as the last statement makes the element';
    store 4;
    is-deeply %h, {k => 4}, '... and writes it again';
}
{
    my %h;
    my $x := %h<k>;
    sub swap($v) { my $old = $x; $x = $v; $old }
    is-deeply swap(1), Any, 'a copy of the variable taken before the write is a value';
    is-deeply swap(2), 1, '... and so is the next one';
}
{
    my Int %h;
    my $x := %h<k>;
    sub store($v) { $x = $v }
    throws-like { store 'a' }, X::TypeCheck::Assignment, 'the type of the hash is checked';
    store Nil;
    is-deeply %h<k>, Int, 'Nil gives the type of the hash';
}
{
    my %h is default(7);
    my $x := %h<k>;
    sub store($v) { $x = $v }
    store Nil;
    is %h<k>, 7, 'Nil gives the default of the hash';
    $x = 2;
    store Nil;
    is %h<k>, 7, '... also once the element is there';
}

# Nil given to a sub that assigns a variable outside it.
{
    my Int $x = 1;
    sub store($v) { $x = $v }
    store Nil;
    is-deeply $x, Int, 'Nil resets a typed variable to its type';
}
{
    my $x is default(7) = 1;
    my $y := $x;
    sub store($v) { $y = $v }
    store Nil;
    is $x, 7, 'Nil resets a bound variable to its default';
}
{
    my Int %h = k => 1;
    my $x := %h<k>;
    sub store($v) { $x = $v; 1 }
    store Nil;
    is-deeply %h<k>, Int, 'Nil resets an element to the type of its hash';
}
{
    my $x;
    sub store($v) { $x = $v }
    store (1, 2);
    is $x.raku, '$(1, 2)', 'a list is stored as one item';
}
