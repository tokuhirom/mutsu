use Test;

# A variable that a closure or a nested routine binds another one to
# (`my $w := $z`) can write it, so the two have one container for as long as
# the closure lives (#25641).
plan 29;

{
    sub mk { my $z = 1; -> { my $w := $z; $w++; $z } }
    my &f = mk();
    is "{f()} {f()} {f()}", '2 3 4', 'a declaration that binds the captured variable';
    my &g = mk();
    is g(), 2, '... of its own call';
    is f(), 5, '... each';
}
{
    sub mk { my $z = 1; -> { my $w; $w := $z; $w += 2; $z } }
    my &f = mk();
    is "{f()} {f()}", '3 5', 'a bind after the declaration';
}
{
    sub mk { my $z = 1; -> { my @a; @a[0] := $z; @a[0]++; $z } }
    my &f = mk();
    is "{f()} {f()}", '2 3', 'an array element';
}
{
    sub mk { my $z = 1; -> { my %h; %h<a> := $z; %h<a>++; $z } }
    my &f = mk();
    is "{f()} {f()}", '2 3', 'a hash element';
}
{
    sub mk { my $z = 1; (-> { my $w := $z; $w = 7 }, -> { $z }) }
    my (&write, &read) = mk();
    write();
    is read(), 7, 'another closure sees the write';
}

# The caller of a routine can have a variable of the same name.
{
    my $x = 1;
    my $y;
    sub g { $y := $x }
    { my $x = 5; g() }
    $y = 9;
    is $x, 9, 'a routine binds the variable it closes over';
}
{
    my $x = 1;
    sub g { my $w := $x; $w = 4 }
    sub around($x) { g(); $x }
    is around(6), 6, 'a parameter of the caller stays';
    is $x, 4, '... and the variable of the routine is written';
}

# What is bound to a read-only variable is read-only.
{
    sub f($p) { -> { my $w := $p; $w = 3 } }
    throws-like { f(1)() }, X::AdHoc, 'a parameter';
    sub g($p) { -> { my $w; $w := $p; $w = 3 } }
    throws-like { g(1)() }, X::AdHoc, 'a parameter bound later';
    sub h($p) { my $z := $p; -> { my $w := $z; $w = 3 } }
    throws-like { h(1)() }, X::AdHoc, 'a variable bound to a parameter';
    sub n($p) { my $z := $p; my &c = { my $w := $z; $w = 3 }; try c(); "$z $p" }
    is n(1), '1 1', '... keeps its value';
    sub r($p) { my $z := $p; my &c = { my $w := $z; $w }; my $k = 4; $z := $k; $z = 5; "&c() $k" }
    is r(1), '5 5', '... until it is bound to a writable one';
}
{
    my $x = 1;
    sub f($p) { my $z := $p; my &c = { my $w := $z; $w = 3 }; try c(); $z }
    is f($x), 1, 'the argument is a variable';
    lives-ok { $x = 5 }, '... that stays writable';
    is $x, 5, '... and takes the store';
    my @a = 1, 2;
    for @a -> $v { my $z := $v; my &c = { my $w := $z; $w = 3 }; try c() }
    is-deeply @a, [1, 2], 'elements behind a loop parameter';
    lives-ok { @a[0] = 7 }, '... stay writable';
    sub w($p is rw) { my $z := $p; my &c = { my $w := $z; $w = 3 }; c() }
    w($x);
    is $x, 3, 'an rw parameter takes the store';
}

# Defaults and types go with the container.
{
    sub mk { my $z is default(4) = 1; -> { my $w := $z; $w = Nil; $z } }
    is mk()(), 4, 'the default of the captured variable';
    sub typed { my Int $z = 1; -> { my $w := $z; $w = 'a' } }
    throws-like { typed()() }, X::TypeCheck::Assignment, 'its type';
    sub same { my $z = 1; -> { my $w := $z; $w =:= $z } }
    ok same()(), 'the two are one container';
    my $z = 1;
    my &c = { my $w := $z; $w = 6; $z };
    is c(), 6, 'a closure called in the frame of the variable';
    is $z, 6, '... writes the variable of that frame';
}

# An `our` variable that a method binds.
{
    my $var = 42;
    my class K {
        our $x;
        method bind { $x := $var }
        method get { $x }
        method set($new) { $x = $new }
    }
    K.bind;
    is K.get, 42, 'an `our` variable of a class';
    $var = 23;
    is K.get, 23, '... follows the variable it is bound to';
    K.set(19);
    is $var, 19, '... and writes it';
}
