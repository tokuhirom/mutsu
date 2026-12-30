use Test;

# A `:=` that fails, by the type of its value or because the value dies, leaves
# the variable bound and assignable as it was.

plan 22;

{
    my Int $l = 1;
    my Int $n := $l;
    try { $n := "x" };
    lives-ok { $n = 5 }, 'a variable is assignable after a refused bind';
    is $n, 5, '... holds the value';
    is $l, 5, '... and is still bound to the other one';
}
{
    my Int $n = 1;
    { $n := "x"; CATCH { default { } } }
    $n = 6;
    is $n, 6, 'a CATCH in the block of the bind';
}
{
    my $l = 1;
    my $n = 2;
    try { $n := die "x" };
    $n = $l;
    $l = 9;
    is $n, 1, 'an assignment after a bind whose value died copies';
}
{
    my Int $n := 3;
    try { $n := "x" };
    dies-ok { $n = 5 }, 'a variable bound to a value stays read-only';
    is $n, 3, '... with its value';
}

class A {
    has Int $.n = 4;
    has $.u;
    method typed { try { $!n := "x" }; $!n = 5; $!n }
    method other { $!n = 6; $!n }
    method refused { try { $!n := "x" } }
    method died { my @l = 1, 2; $!u := @l[0]; try { $!u := die "x" }; $!u = 9; "@l[] $!u" }
    method bound {
        my Int $l = 1;
        $!n := $l;
        my &c = { $!n := "x" };
        try c;
        $!n = 5;
        "$l $!n"
    }
    method thrice { my $r = ''; for ^3 { try { $!n := "x" }; $!n = $_; $r ~= $!n }; $r }
}
is A.new.typed, 5, 'an attribute is assignable after a refused bind';
{
    my $a = A.new;
    $a.refused;
    is $a.other, 6, '... from another method';
    is $a.n, 6, '... and for its accessor';
}
is A.new.died, '9 2 9', 'an attribute whose new value died keeps its container';
is A.new.bound, '5 5', 'a refused bind in a closure';
is A.new.thrice, '012', 'in a loop';
{
    my Int @l = 1, 2;
    my Int @n := @l;
    try { @n := 5 };
    @n[0] = 7;
    is @l, '7 2', 'an array stays bound';
}

# A variable declared by a bind keeps its type for the next bind.
{
    my Int $l = 1;
    my Int $n := $l;
    throws-like { my Int $m := $l; $m := "x"; }, X::TypeCheck::Binding,
        'a value of another type is refused', message => /'expected Int but got Str'/;
    dies-ok { my Int $m := 3; $m := "x" }, '... when it was bound to a value';
    $n := 7;
    is $n, 7, 'one of its type is not';
    is $l, 1, '... and leaves the first container alone';
}
{
    my Int $n := 3;
    { my $n = 2; $n := "x"; is $n, 'x', 'an inner untyped variable of the name' }
    { my Str $n := "a"; $n := "b"; is $n, 'b', 'an inner variable of another type' }
    is $n, 3, 'the outer one is another variable';
}
{ my $n = 2; $n := "x"; is $n, 'x', 'a later block has a variable of its own' }
