use v6;
use Test;

# The source of an element bind is the variable in scope, not an outer one of
# the name that a closure uses (#25828).

plan 21;

my &f = { "outer" };
my $x = 1;
my $keep = { &f = { "changed" }; $x = 2 };

{
    my @e;
    sub pos(&f) { @e[0] := &f }
    pos({ "param" });
    is @e[0](), "param", 'a code parameter in an array';
    my %e;
    sub key(&f) { %e<a> := &f }
    key({ "param" });
    is %e<a>(), "param", '... in a hash';
    sub deep(&f) { %e<b><c> := &f }
    deep({ "param" });
    is %e<b><c>(), "param", '... deeper';
    sub slice(&f) { %e<d e> := (&f, &f) }
    slice({ "param" });
    is %e<d>() ~ %e<e>(), "paramparam", '... in a slice';
    sub method-pos(&f) { @e.BIND-POS(1, &f) }
    method-pos({ "param" });
    is @e[1](), "param", '... with BIND-POS';
    sub method-key(&f) { %e.BIND-KEY('g', &f) }
    method-key({ "param" });
    is %e<g>(), "param", '... with BIND-KEY';
    sub many(&f) { for ^3 -> $i { @e[$i] := &f } }
    many({ "param" });
    is @e.map({ $_() }).join, "param" x 3, '... in a loop';
    is f(), "outer", 'the outer routine stays';
}
{
    my @e;
    sub copied(&f is copy) { @e[0] := &f; &f = { "new" } }
    copied({ "param" });
    is @e[0](), "new", 'a parameter that is a copy shares its container';
}
{
    my %e;
    {
        my $x = 5;
        %e<a> := $x;
        $x = 6;
        is %e<a>, 6, 'a variable that hides another shares its container';
        %e<a> = 8;
        is $x, 8, '... both ways';
    }
    is $x, 1, '... the outer one stays';
}
{
    my @e;
    {
        my $x = 5;
        @e.BIND-POS(0, $x);
        $x = 6;
        is @e[0], 6, '... with BIND-POS';
    }
    my %e;
    {
        my $x = 5;
        %e.BIND-KEY('a', $x);
        $x = 6;
        is %e<a>, 6, '... with BIND-KEY';
        %e<b><c> := $x;
        $x = 7;
        is %e<b><c>, 7, '... deeper';
    }
    is $x, 1, '... the outer one stays';
}
{
    my %e;
    for 1..3 { my $x = $_; %e{$_} := $x; $x += 10 }
    is %e{1..3}, (11, 12, 13), 'in a loop, each its own';
}
{
    my $x = 1;
    my %e;
    { my $x = 1; %e<a> := $x; $x = 6 }
    is (%e<a>, $x), (6, 1), 'two of the same value';
}
$keep();
is f(), "changed", 'the closure still changes the outer routine';
is $x, 2, '... and variable';
{
    my &f = { "in" };
    my @e;
    @e[0] := &f;
    &f = { "in2" };
    is @e[0](), "in2", 'a code variable that hides another';
}
