use Test;

# An element bound to one that is reached through it, a slice bound to itself,
# and an element bound to a read-only parameter of a conditional (#25863).

plan 31;

{
    my %h;
    %h<n> := %h<n><m>;
    nok %h<n>.defined, 'an unwritten element below itself is undefined';
    %h<n> ~= 't';
    is-deeply %h, { n => { m => 't' } }, 'an operator assignment';
}
{
    my %h;
    %h<n> := %h<n><m>;
    %h<n> = 1;
    is-deeply %h, { n => { m => 1 } }, 'an assignment';
    %h<n><m> = 2;
    is-deeply %h, { n => { m => 2 } }, '... and one to the element below';
}
{
    my %h;
    %h<n> := %h<n><m><o>;
    %h<n> = 2;
    is-deeply %h, { n => { m => { o => 2 } } }, 'two steps below';
}
{
    my @a;
    @a[0] := @a[0][1];
    @a[0] = 5;
    is @a.gist, '[[(Any) 5]]', 'an element of an array';
}
{
    my @a;
    @a[0] := @a[0]<x>;
    @a[0] = 5;
    is-deeply @a, [{ x => 5 },], 'an array and a hash';
}
{
    my @a;
    @a[0] := @a[0][1];
    my $r := @a[0];
    $r = 5;
    is @a.gist, '[[(Any) 5]]', 'through a variable bound to it';
}
{
    my %h;
    %h<n> := %h<n><m>;
    sub f($x is rw) { $x = 3 }
    f(%h<n>);
    is-deeply %h, { n => { m => 3 } }, 'through a parameter';
}
{
    my %h;
    %h<n> := %h<n><m>;
    $_ = 3 for %h<n>;
    is-deeply %h, { n => { m => 3 } }, 'through a topic';
}

# Slices.
{
    my %h = k => 4;
    %h<k n> := %h<k n>;
    is %h<k>, 4, 'a slice bound to itself';
    %h<k n> = 5, 6;
    is-deeply %h, { k => 5, n => 6 }, '... can be written';
}
{
    my %h;
    %h<a b> := %h<b a>;
    lives-ok { %h<a> = 5 }, 'a slice bound to itself crosswise';
    is %h<a>, 5, '... can be written';
}
{
    my Int %h;
    %h<a b> := %h<a b>;
    throws-like { %h<a> = 'x' }, X::TypeCheck::Assignment, 'the type of the hash stays';
    %h<a> = 3;
    is %h<a>, 3, '... for a value of the type';
}

# A parameter without a trait is read-only, whatever name leads to it.
sub refused(&code, $what) {
    dies-ok &code, $what;
}
if 3 -> $z {
    my @a;
    @a[0] := $z;
    refused { @a[0] = 5 }, 'if';
    is $z, 3, '... keeps its value';
}
unless 0 -> $z {
    my %h;
    %h<a> := $z;
    refused { %h<a> = 5 }, 'unless';
    is $z, 0, '... keeps its value';
}
if 0 { }
elsif 3 -> $z {
    my @a;
    @a[0] := $z;
    refused { @a[0] = 5 }, 'elsif';
}
if 0 { }
else -> $z {
    my @a;
    @a[0] := $z;
    refused { @a[0] = 5 }, 'else';
}
if 3 -> $z {
    for 1 {
        my @a;
        @a[0] := $z;
        refused { @a[0] = 5 }, 'in a nested block';
    }
}
if 3 -> $z {
    my @a;
    @a[0] := (True ?? $z !! 4);
    refused { @a[0] = 5 }, 'through a conditional';
}
if 3 -> $z {
    my %h;
    %h<a b> := $z, 4;
    refused { %h<a> = 5 }, 'through a slice';
}
{
    my $z = 1;
    my %h;
    if 3 -> $z {
        %h<a> := $z;
        refused { %h<a> = 5 }, 'with a variable of the same name outside';
        is $z, 3, '... the parameter stays';
    }
    is $z, 1, '... and the variable too';
}
{
    my $q = 3;
    if $q -> $z is rw { my @a; @a[0] := $z; @a[0] = 5 }
    is $q, 5, 'an `is rw` parameter is written';
    if $q -> $z is copy { my @a; @a[0] := $z; @a[0] = 6; is $z, 6, 'and an `is copy` one' }
    is $q, 5, '... alone';
}
