use Test;

# `&[OP=]` names the assignment form of every infix operator (#24151).

plan 13;

{
    my $v = 7;
    is &[mod=]($v, 3), 1, 'mod= returns the new value';
    is $v, 1, '... and assigns it';
}
{
    my $v = 7;
    &[div=]($v, 2);
    is $v, 3, 'div=';
}
{
    my $w = 3;
    &[**=]($w, 2);
    is $w, 9, 'a statement that starts with &[**=] is a call';
}
{
    my $v = "ab";
    &[x=]($v, 3);
    is $v, "ababab", 'x=';
}
{
    my $v = 7;
    my &m = &[lcm=];
    m($v, 3);
    is $v, 21, 'the routine held in a variable';
}
{
    my $v = 7;
    infix:<mod=>($v, 4);
    is $v, 3, 'the infix:<> spelling';
}
{
    my $v = 5;
    &infix:<<+<=>>($v, 1);
    is $v, 10, 'a shift';
}
{
    my $v = 7;
    &[(|)=]($v, 3);
    is-deeply $v, set(7, 3), 'a set operator';
}
{
    my sub f(\t) { t mod= 4 }
    my $v = 7;
    f($v);
    is $v, 3, 'a word operator assigns through a sigilless name';
}
{
    my %h = a => 7;
    %h<a> (|)= 4;
    is-deeply %h<a>, set(7, 4), 'a set operator on a hash element';
}

# Comparison operators have no assignment form.
throws-like 'my $v = 7; $v eq= 3', X::Syntax::CannotMeta, 'eq= is refused';
throws-like 'my $v = 7; $v leg= 3', X::Syntax::CannotMeta, 'leg= is refused';
