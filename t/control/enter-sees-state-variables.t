use v6;
use Test;

# An ENTER phaser runs with the kept value of the state variables of its block,
# and the initializer still runs at the declaration on the first entry (#25139).

plan 16;

{
    sub f() { state $n = 0; ENTER $n++; $n }
    is (f(), f(), f()).join(' '), '0 1 2', 'an initialized scalar';
}
{
    sub f() { state $n = 0; ENTER { $n++ }; $n }
    is (f(), f(), f()).join(' '), '0 1 2', 'an ENTER block';
}
{
    sub f() { state $n; ENTER $n++; $n }
    is (f(), f(), f()).join(' '), '1 2 3', 'without an initializer the first value stays';
}
{
    sub f() { state $n = 5; ENTER $n = 9; $n }
    is (f(), f(), f()).join(' '), '5 9 9', 'the initializer wins once';
}
{
    my @seen;
    sub f() { state $n = 5; ENTER { @seen.push($n // 'none') }; $n++ }
    f(); f();
    is @seen.join(' '), 'none 6', 'what ENTER reads';
}
{
    sub f() { state @a = 1, 2; ENTER @a.push(3); @a.elems }
    is (f(), f(), f()).join(' '), '2 3 4', 'an array';
}
{
    sub f() { state %h; ENTER %h<a>++; %h<a> }
    is (f(), f(), f()).join(' '), '1 2 3', 'a hash';
}
{
    sub f() { state Int @a; ENTER @a = (); @a.push(1); @a.elems }
    is (f(), f()).join(' '), '1 1', 'a typed array that ENTER empties';
}
{
    sub f() { state Int $n = 5; ENTER $n++; $n }
    is (f(), f()).join(' '), '5 6', 'a typed scalar';
}
{
    sub f() { state $n is default(9) = 4; ENTER $n++; $n }
    is (f(), f()).join(' '), '4 5', 'is default and an initializer';
}
{
    my $made = 0;
    sub f() { state $n = do { $made++; 3 }; ENTER $n++; $n }
    f(); f(); f();
    is $made, 1, 'the initializer runs once';
}
{
    my @c = (^2).map: { sub () { state $n = 0; ENTER $n++; $n } };
    is (@c[0](), @c[0](), @c[1]()).join(' '), '0 1 0', 'each clone has its own';
}
{
    my @seen;
    for 1..3 { state @n; ENTER @n.push(1); @seen.push(@n.elems) }
    is @seen.join(' '), '1 2 3', 'a loop';
}
{
    is (1..3).map({ state $n = 0; ENTER $n++; $n + 0 }).join(' '), '0 1 2', 'the block of a map';
}
{
    sub f() { state $n = 0; my $x = ENTER { $n++; 7 }; $n }
    is (f(), f(), f()).join(' '), '0 1 2', 'an ENTER written as a term';
}
{
    sub f() { ENTER my $k = 3; state $n = 1; $n += $k }
    f();
    is f(), 7, 'a variable no ENTER names';
}
