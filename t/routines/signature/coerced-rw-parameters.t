use Test;

# An `is rw` or `is raw` parameter of a coercion type binds the caller's
# container when the value has the type already, and else the converted value,
# which is immutable (#25995).

plan 17;

{
    my $c = "01";
    sub f(Numeric(Str) :$b! is rw) { $b }
    is-deeply f(:b($c)), 1, 'a named parameter is converted';
    is-deeply $c, "01", '... and the variable keeps its value';
}
{
    my $c = "1";
    sub f(Int() :$x! is rw) { $x = 5; $x }
    throws-like { f(:x($c)) }, Exception, message => /immutable/, 'the converted value takes no store';
    is-deeply $c, "1", '... and the variable is not changed';
    my $n = 4;
    is f(:x($n)), 5, 'a value of the type is bound in its container';
    is $n, 5, '... which the store reaches';
}
{
    my $c = "4";
    my &g = { $c };
    sub f(Int() :$b! is raw) { try $b = 9; $b }
    is-deeply f(:b($c)), 4, 'an is raw parameter given a captured variable';
    is-deeply g(), "4", '... leaves it alone';
}
{
    my $d = "4";
    my $seen;
    for $d -> Numeric() $n is rw { $seen = $n; try $n = 7 }
    is-deeply $seen, 4, 'the parameter of a for loop over a variable';
    is-deeply $d, "4", '... which keeps its value';
    my &f = { for $d -> Numeric() $n is rw { $seen = $n + 1 } };
    f();
    is-deeply $seen, 5, '... also in a closure';
}
{
    my @d = 4, "5";
    my @seen;
    for @d -> Int() $n is rw { try $n = 7; @seen.push($n) }
    is-deeply @seen, [7, 5], 'an item that needs no conversion is written';
    is-deeply @d, [7, "5"], '... and one that does is not';
}
{
    my @d = 4, "5";
    for @d <-> Int() $n { try $n = 8 }
    is-deeply @d, [8, "5"], 'the same with <->';
    for @d -> Int() $n is copy { $n = 1 }
    is-deeply @d, [8, "5"], 'a copy never reaches the array';
}
{
    my %h = a => "5";
    for %h.values -> Int() $n is rw { try $n = 1 }
    is-deeply %h, { a => "5" }, 'the values of a hash';
    for 1 { for "3" -> Int() $n { }; my $n = 2; $n = 3; is $n, 3, 'the name is writable after the loop' }
}
