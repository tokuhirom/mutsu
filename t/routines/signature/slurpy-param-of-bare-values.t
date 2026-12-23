use Test;

# A `*@x` holds the bare values when no argument has a container, so its
# elements cannot be written (#23118).

plan 35;

sub refused($desc, &code) {
    dies-ok &code, $desc;
}

{
    sub assign(*@x) { @x[0] = 5; @x }
    refused 'element assignment', { assign(1) };
    throws-like { assign(1) }, X::AdHoc, message => 'Cannot assign to an immutable value';
    refused 'an arithmetic result has no container', { my $u = 1; assign($u + 1) };
    refused 'an interpolated string has no container', { my $u = 1; assign("a$u") };
    refused 'a type object has no container', { assign(Int) };
    is-deeply assign(my $u = 1), [5], 'an assigned variable gives a container';
    my $v = 1;
    is-deeply assign($v), [5], 'a variable argument gives a writable element';
    is $v, 1, '... that is not the variable itself';
    my @a = 1, 2;
    is-deeply assign(@a), [5, 2], 'an array argument gives writable elements';
    is-deeply @a, [1, 2], '... that are not the elements of the array';
    is-deeply assign(1, $v), [5, 1], 'one container is enough to make every element writable';
    is-deeply assign((1, 2)), [5, 2], 'a list argument gives writable elements';
    is-deeply assign(1..2), [5, 2], 'a range argument gives writable elements';
}

{
    sub postinc(*@x) { @x[0]++ }
    sub addassign(*@x) { @x[0] += 1 }
    sub topic(*@x) { $_++ for @x }
    sub rw-param(*@x) { for @x <-> $v { $v = 3 } }
    sub mapped(*@x) { @x.map({ $_++ }).eager }
    sub sliced(*@x) { @x[0, 1] = 4, 5 }
    sub swapped(*@x) { (@x[0], @x[1]) = (@x[1], @x[0]) }
    refused '++ on an element', { postinc(1) };
    refused '+= on an element', { addassign(1) };
    refused '++ on the topic of a for loop', { topic(1) };
    refused 'a <-> loop parameter', { rw-param(1) };
    refused '++ on the topic of a map', { mapped(1) };
    refused 'a slice assignment', { sliced(1, 2) };
    refused 'a swap of two elements', { swapped(1, 2) };
}

{
    sub name-of(*@x) { @x[0].VAR.^name }
    is name-of(1), 'Int', '.VAR of a bare element is the value';
    is name-of(my $ = 1), 'Scalar', '.VAR of an element from a variable is a Scalar';
}

{
    class C { method m(*@x) { @x[0] = 5; @x } }
    refused 'a method', { C.m(1) };
    refused 'a method on an instance', { C.new.m(1, 2) };
    my $v = 1;
    is-deeply C.m($v), [5], 'a method called with a variable';
    my &p = -> *@x { @x[0] = 5; @x };
    refused 'a pointy block', { p(1) };
    is-deeply p($v), [5], 'a pointy block called with a variable';
    multi mu(*@x) { @x[0] = 5; @x }
    nok (try { mu(1); True }), 'a multi';
    is-deeply p((1, 2)), [5, 2], 'a pointy block called with a list';
}

{
    sub pushed(*@x) { @x.push(2); @x[1] = 7; @x }
    is-deeply pushed(1), [1, 7], 'a pushed element is writable';
    sub reassigned(*@x) { @x = 3, 4; @x[0] = 7; @x }
    is-deeply reassigned(1), [7, 4], 'a reassigned array is writable';
    sub copied(*@x) { my @y = @x; @y[0] = 7; @y }
    is-deeply copied(1), [7], 'a copy of the array is writable';
    sub copy(*@x is copy) { @x[0] = 5; @x }
    is-deeply copy(1), [5], '`is copy` is writable';
    sub plus(+@x) { @x[0] = 5; @x }
    is-deeply plus(1), [5], '+@x is writable';
    sub double(**@x) { @x[0] = 5; @x }
    is-deeply double(1), [5], '**@x is writable';
}
