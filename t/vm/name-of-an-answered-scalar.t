use Test;

plan 6;

# What a block answers is the container of its variable, and knows its name.

{
    my &f = { my $y = $_; my $z = $y.raku; $y };
    is f(1).VAR.name, '$y', 'a block that calls a method on it';
    f(1) = 3;
    my $o := f(1);
    is $o.VAR.name, '$y', 'bound to another name';
    $o = 3;
    is $o, 3, '... and it is a container';
}
{
    my &f = -> $a { my $y = $a; for 1 { $y++ }; $y };
    is f(1).VAR.name, '$y', 'a block with a loop';
}
{
    my &f = -> $a { my $y = $a; my $z = 2; $y };
    is f(1).VAR.name, '$y', 'a block that declares another variable after it';
}
{
    my &f = -> $a { my $y = $a; my $z := $y; $z++; $y };
    is f(1).VAR.name, '$y', 'a block that binds another name to it';
}
