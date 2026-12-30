use v6;
use Test;

# What a sigilless term is bound to stays its own after a nested block bound a
# term of the same name (#25651).

plan 16;

{
    my \e = Any;
    { my \e = my $x; e = 3 }
    my &c = { e };
    throws-like { e<a> = 9 }, X::Assignment::RO,
        'an element of a type object a term is bound to, after a nested block';
    is-deeply c(), Any, '... and the term still is the type object';
}
{
    my \e = Any;
    if 1 { my \e = my $x; e = 3 }
    my &c = { e };
    throws-like { e<a> = 9 }, X::Assignment::RO, '... after a branch';
    is-deeply c(), Any, '... with the term unchanged';
}
{
    my \e = 5;
    for 1..2 { my \e = my $x; e = 3 }
    my &c = { e };
    dies-ok { e = 9 }, 'a term bound to a value, after a loop';
    is c(), 5, '... keeps the value';
}
{
    my \e = my $o = 5;
    { my \e = 6; { my \e = my $x; e = 3 }; is e, 6, 'a term between two others' }
    my &c = { e };
    e = 8;
    is c(), 8, 'the outermost term still writes its variable';
    is $o, 8, '... which has the value';
}

{
    my @a = 1, 2;
    my $u;
    sub answer { $u }
    my \e = (@a[3] := answer());
    my &c = { e = 9 };
    throws-like { c() }, X::Assignment::RO,
        'a term of an element bound to what a sub answered';
    is-deeply e, Any, '... is that value';
}
{
    my $x = 1;
    my @a;
    my \e = (@a[0] := $x);
    my &c = { e = 9 };
    c();
    is $x, 9, 'a term of an element bound to a variable writes the variable';
}

{
    my $x = 5;
    my Int \e = $x;
    sub change { if 1 { my \e = 7 }; e ~~ s/5/6/; e }
    is change(), '6', 'the type of a term is not one of its variable';
    is $x, '6', '... which took the string';
}
{
    my $x = 5;
    my \e = $x;
    sub change { if 1 { my \e = 7 }; temp e = 9; e }
    is change(), 9, 'temp of a term after a nested one';
    is $x, 5, '... is taken back';
}
