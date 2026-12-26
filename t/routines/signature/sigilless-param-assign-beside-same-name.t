use Test;

# An assignment to a sigilless parameter `\x` that was handed a value dies. It
# does not write to a variable `$x` of the surroundings, whatever an earlier call
# was given (#24313). Expected values from rakudo.

plan 36;

{
    my $x = 7;
    sub f(\x) { x = 5 }
    f($x);
    is $x, 5, 'the variable: ' ~ 'sub f(\x) { x = 5 }';
    $x = 1;
    dies-ok { f(42) }, 'a value: ' ~ 'sub f(\x) { x = 5 }';
    is $x, 1, 'the variable stays: ' ~ 'sub f(\x) { x = 5 }';
}
{
    my $x = 7;
    sub f(\x) { x = 5; 1 }
    f($x);
    is $x, 5, 'the variable: ' ~ 'sub f(\x) { x = 5; 1 }';
    $x = 1;
    dies-ok { f(42) }, 'a value: ' ~ 'sub f(\x) { x = 5; 1 }';
    is $x, 1, 'the variable stays: ' ~ 'sub f(\x) { x = 5; 1 }';
}
{
    my $x = 7;
    sub f(\x) { x = 5 if x; 1 }
    f($x);
    is $x, 5, 'the variable: ' ~ 'sub f(\x) { x = 5 if x; 1 }';
    $x = 1;
    dies-ok { f(42) }, 'a value: ' ~ 'sub f(\x) { x = 5 if x; 1 }';
    is $x, 1, 'the variable stays: ' ~ 'sub f(\x) { x = 5 if x; 1 }';
}
{
    my $x = 7;
    sub f(\x) { if x { x = 5 }; 1 }
    f($x);
    is $x, 5, 'the variable: ' ~ 'sub f(\x) { if x { x = 5 }; 1 }';
    $x = 1;
    dies-ok { f(42) }, 'a value: ' ~ 'sub f(\x) { if x { x = 5 }; 1 }';
    is $x, 1, 'the variable stays: ' ~ 'sub f(\x) { if x { x = 5 }; 1 }';
}
{
    my $x = 7;
    sub f(\x) { my $r = (x = 5); $r }
    f($x);
    is $x, 5, 'the variable: ' ~ 'sub f(\x) { my $r = (x = 5); $r }';
    $x = 1;
    dies-ok { f(42) }, 'a value: ' ~ 'sub f(\x) { my $r = (x = 5); $r }';
    is $x, 1, 'the variable stays: ' ~ 'sub f(\x) { my $r = (x = 5); $r }';
}
{
    my $x = 7;
    sub f(\x) { (x = 5) }
    f($x);
    is $x, 5, 'the variable: ' ~ 'sub f(\x) { (x = 5) }';
    $x = 1;
    dies-ok { f(42) }, 'a value: ' ~ 'sub f(\x) { (x = 5) }';
    is $x, 1, 'the variable stays: ' ~ 'sub f(\x) { (x = 5) }';
}
{
    my $x = 7;
    sub f(\x) { for ^1 { x = 5 }; 1 }
    f($x);
    is $x, 5, 'the variable: ' ~ 'sub f(\x) { for ^1 { x = 5 }; 1 }';
    $x = 1;
    dies-ok { f(42) }, 'a value: ' ~ 'sub f(\x) { for ^1 { x = 5 }; 1 }';
    is $x, 1, 'the variable stays: ' ~ 'sub f(\x) { for ^1 { x = 5 }; 1 }';
}
{
    my $x = 7;
    sub f(\x) { x += 5; 1 }
    f($x);
    is $x, 12, 'the variable: ' ~ 'sub f(\x) { x += 5; 1 }';
    $x = 1;
    dies-ok { f(42) }, 'a value: ' ~ 'sub f(\x) { x += 5; 1 }';
    is $x, 1, 'the variable stays: ' ~ 'sub f(\x) { x += 5; 1 }';
}
{
    my $x = 7;
    sub f(\x) { x++; 1 }
    f($x);
    is $x, 8, 'the variable: ' ~ 'sub f(\x) { x++; 1 }';
    $x = 1;
    dies-ok { f(42) }, 'a value: ' ~ 'sub f(\x) { x++; 1 }';
    is $x, 1, 'the variable stays: ' ~ 'sub f(\x) { x++; 1 }';
}
{
    my $x = 7;
    multi f(\x) { x = 5 }
    f($x);
    is $x, 5, 'the variable: ' ~ 'multi f(\x) { x = 5 }';
    $x = 1;
    dies-ok { f(42) }, 'a value: ' ~ 'multi f(\x) { x = 5 }';
    is $x, 1, 'the variable stays: ' ~ 'multi f(\x) { x = 5 }';
}
{
    my $x = 7;
    my &f = -> \x { x = 5 }
    f($x);
    is $x, 5, 'the variable: ' ~ 'my &f = -> \x { x = 5 }';
    $x = 1;
    dies-ok { f(42) }, 'a value: ' ~ 'my &f = -> \x { x = 5 }';
    is $x, 1, 'the variable stays: ' ~ 'my &f = -> \x { x = 5 }';
}
{
    my $x = 7;
    my class C { method f(\x) { x = 5 } }
    C.f($x);
    is $x, 5, 'the variable: ' ~ 'class C { method f(\x) { x = 5 } }';
    $x = 1;
    dies-ok { C.f(42) }, 'a value: ' ~ 'class C { method f(\x) { x = 5 } }';
    is $x, 1, 'the variable stays: ' ~ 'class C { method f(\x) { x = 5 } }';
}
