use Test;

# An assignment glued to the name of a routine writes to what a call without
# arguments answers. With white space in between, the name takes arguments.

plan 24;

{
    my $x = 1;
    sub f is rw { $x }
    f=3;
    is $x, 3, 'f=3 writes to the container the routine answers';
    f+=3;
    is $x, 6, 'f+=3';
    f++;
    is $x, 7, 'f++';
    f--;
    is $x, 6, 'f--';
    f*=2;
    is $x, 12, 'f*=2';
    f/=4;
    is $x, 3, 'f/=4';
    f**=2;
    is $x, 9, 'f**=2';
    f~=1;
    is $x, '91', 'f~=1';
    my $y = (f=5);
    is $x, 5, 'in an expression';
    is $y, 5, '... which answers the value';
    is f==5, True, 'f==5 compares';
    is-deeply (f=>5), (:f(5)), 'f=>5 is a pair';
}
{
    my $x;
    sub f is rw { $x }
    f//=3;
    is $x, 3, 'f//=3';
    $x = 0;
    f||=4;
    is $x, 4, 'f||=4';
}
{
    my @a;
    sub f is rw { @a }
    f=1, 2;
    is-deeply @a, [1, 2], 'an array takes the list';
}
{
    my $x = 1;
    later=3;
    is $x, 3, 'a routine declared further down';
    sub later is rw { $x }
}
{
    my $x;
    sub f { 9 }
    sub g(\f) { f=3; f+=1 }
    g($x);
    is $x, 4, 'a sigilless parameter hides the routine';
}

throws-like 'sub f { 3 }; f=3', X::Assignment::RO,
    message => 'Cannot modify an immutable Int (3)', 'an answered value is immutable';
throws-like 'sub f { 3 }; f+=3', X::Assignment::RO,
    message => 'Cannot modify an immutable Int (3)', '... for a compound assignment too';
throws-like 'now = 3', X::Assignment::RO, message => /'immutable Instant'/, 'now = 3';
throws-like 'my $x = (time = 3)', X::Assignment::RO, message => /'immutable Int'/, 'time = 3';
throws-like 'Inf = 3', X::Assignment::RO,
    message => 'Cannot modify an immutable Num (Inf)', 'Inf = 3';
throws-like 'class C { method m { self = 3 } }; C.new.m', X::Assignment::RO,
    message => 'Cannot modify an immutable C (C.new)', 'self = 3';
throws-like 'role R { } = 3', X::Assignment::RO,
    message => "Cannot modify an immutable 'R' type object", 'a role declaration';
