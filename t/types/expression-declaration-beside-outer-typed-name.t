use Test;

# A `my $x` written inside an expression is a variable of its own: the type of
# an enclosing `$x` does not apply to it.

plan 13;

my Int $x = 1;

{
    my $seen;
    if (my $x = "a") { $seen = $x }
    is $seen, "a", 'in the condition of an if';
}
{
    is (my $x = "b"), "b", 'as an argument';
    $x = 2.5;
    is $x, 2.5, '... and a later store of another type';
}
{
    my $n = 0;
    my @seen;
    while (my $x = "c$n") && $n < 2 { $n++; @seen.push: $x }
    is @seen, <c0 c1>, 'in the condition of a while';
}
{
    my @r = (my $x = "d"), 1;
    is $x, "d", 'in a list';
}
{
    my &c = { (my $x = "in"); $x = 7e0; $x };
    is c(), 7e0, 'in a closure';
}
{
    is (my $x is default("dd") = Nil), "dd", 'with a default';
    $x = "t";
    is $x, "t", '... and a later store';
}

sub routine { my Str $s = "s"; my $in; { (my $s = 5); $s = 1/2; $in = $s }; "$in $s" }
is routine(), "0.5 s", 'in a routine';

sub states { my Int $x = 1; { (state $x = "q"); $x ~= "r"; $x } }
is (states(), states()), <qr qr>, 'a state variable';

{
    (my Str $x = "g");
    dies-ok { $x = 3 }, 'its own type is checked';
}
dies-ok { $x = "z" }, 'the outer variable keeps its type';
is $x, 1, '... and its value';
