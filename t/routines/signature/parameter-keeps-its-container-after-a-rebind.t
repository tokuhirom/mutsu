use Test;

# A parameter that takes a variable's container keeps that container when the
# running routine binds the variable to another one: a write through the
# parameter does not reach the other variable, neither at once nor on return.

plan 21;

my $a;
my $b;
sub reset { my $x = 1; my $y = 2; $a := $x; $b := $y }

class C {
    method raw($h is raw)      { $a := $b; $h = 5; $h }
    method raw-first($h is raw) { $h = 5; $a := $b; $h }
    method term(\h)            { $a := $b; h = 5; h }
    method named-too(\h, *%)   { $a := $b; h = 5; h }
    method capture(|c)         { $a := $b; c[0] = 5; c[0] }
    method slurpy(**@h is raw) { $a := $b; @h[0] = 5; @h[0] }
    method named(:$h is raw)   { $a := $b; $h = 5; $h }
}
for <raw raw-first term named-too capture slurpy> -> $m {
    reset;
    is C."$m"($a), 5, "method $m: the parameter has the value written";
    is-deeply [$a, $b], [2, 2], "method $m: the variables have not";
}
reset;
is C.named(h => $a), 5, 'a named parameter has the value written';
is-deeply [$a, $b], [2, 2], 'and the variables have not';

my &capture = -> |c { $a := $b; c[0] = 5; c[0] };
my &slurpy = -> **@h is raw { $a := $b; @h[0] = 5; @h[0] };
my &read = -> **@h is raw { $a := $b; @h[0] };
reset;
is capture($a), 5, 'a pointy block with a capture';
is-deeply [$a, $b], [2, 2], 'leaves the variables alone';
reset;
is slurpy($a), 5, 'a pointy block with a raw slurpy';
is-deeply [$a, $b], [2, 2], 'does, too';
reset;
is read($a), 1, 'and it reads the old container';

{
    my $x = [1, 2];
    my $y = [3];
    class D { method m(\h) { $x := $y; h = 5; h } }
    is D.m($x), 5, 'a variable that holds an Array';
    is-deeply $y, [3], 'the other Array is left as it was';
}
