use v6;
use Test;

# `:($a) := \(4)` in an EVAL binds the variables of the code around it (#25196).

plan 19;

{
    my $a = 1;
    is EVAL(q[:($a) := \(4); $a]), 4, 'the EVAL sees the new binding';
    is $a, 4, 'and so does the code around it';
}
{
    my ($c, $d) = 1, 2;
    EVAL q[:($c, $d) := \($d, $c)];
    is "$c $d", '2 1', 'two variables';
}
{
    my @a = 1;
    my %h = a => 1;
    EVAL q[:(@a, %h) := \([4, 5], {b => 2})];
    is @a, (4, 5), 'an array';
    is-deeply %h, {b => 2}, 'a hash';
}
{
    my \b = 1;
    EVAL q[:(\b) := \(4)];
    is b, 4, 'a term';
}
{
    my $a = 1;
    my &read = { $a };
    sub named { $a }
    EVAL q[:($a) := \(4)];
    is read(), 4, 'a closure made before sees the new binding';
    is named(), 4, 'and so does a routine';
}
{
    my $a = 1;
    my $x = 5;
    EVAL q[:($a is rw) := \($x)];
    $a = 6;
    is $x, 6, 'an rw parameter binds the container';
}
{
    my $a = 1;
    my $old := $a;
    EVAL q[:($a) := \(4)];
    is "$a $old", '4 1', 'a variable bound to the old container keeps it';
}
{
    my $a = 1;
    { EVAL q[:($a) := \(4)] }
    is $a, 4, 'from an inner block';
}
{
    my $a = 1;
    EVAL q[EVAL q{:($a) := \(4)}];
    is $a, 4, 'from an EVAL in an EVAL';
}
{
    my $a = 1;
    EVAL q[my &h = { :($a) := \(4) }; h()];
    is $a, 4, 'from a closure of the EVAL';
}
{
    my $a = 1;
    EVAL q[my $a = 2; :($a) := \(4)];
    is $a, 1, "a variable of the EVAL's own is another one";
}
{
    my $a = [1, 2];
    EVAL q[:($a) := \(4)];
    is $a, 4, 'a variable that held an array';
    my $seen = '';
    for 1..3 { EVAL q[:($a) := \($_ * 2)]; $seen ~= $a }
    is $seen, '246', 'more than once';
}
{
    my $a = 1;
    EVAL q[:($a) := \(4)];
    dies-ok { $a = 5 }, 'the binding is readonly';
    is $a, 4, 'and keeps its value';
}
throws-like q[my $a = 1; EVAL q{$a := 4}], X::Bind, 'a plain bind is still refused';
