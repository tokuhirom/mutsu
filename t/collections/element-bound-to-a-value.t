use v6;
use Test;

# An element bound to a variable that stands for a bare value takes the value:
# it refuses an assignment, and the variable keeps what it has.
sub refused(&code, $what) {
    throws-like &code, Exception, "$what refuses an assignment",
        message => /'Cannot assign to an immutable value'/;
}

{
    my $l := (1, 2); my @z; @z[0] := $l;
    refused { @z[0] = 9 }, 'an array element bound to a List variable';
    is-deeply $l, (1, 2), '... and the variable keeps its List';
    is @z[0].VAR.^name, 'List', '... the element has no Scalar';
    my @seen; @seen.push($_) for @z[0];
    is @seen.elems, 2, '... and iterates as the List';
}
{
    my $l := 5; my %z; %z<a> := $l;
    refused { %z<a> = 9 }, 'a hash element bound to an Int variable';
    is $l, 5, '... and the variable keeps its value';
    my $m := $l; %z<b> := $m;
    refused { %z<b> = 9 }, 'through a second name';
}
{
    my @v = 1, 2; my $l := @v; my @z; @z[0] := $l;
    refused { @z[0] = 3 }, 'an element bound to a name of an array';
    is @v, (1, 2), '... and the array keeps its elements';
    @z[0][0] = 7; is @v[0], 7, '... which the element still writes';
}
{
    my $l := 5; $l := 7; my @z; @z[0] := $l;
    refused { @z[0] = 9 }, 'a variable bound to a second value';
    is $l, 7, '... keeps it';
    my $v = 2; $l := $v; @z[1] := $l; @z[1] = 9;
    is $v, 9, 'a variable bound to a container hands that on';
}
{
    my $l := (1, 2); my @z;
    sub g { @z[0] := $l; @z[0] = 9 }
    refused { g }, 'a captured variable';
    is-deeply $l, (1, 2), '... and it keeps its List';
}
{
    my $l := 5; my $i = 1; my @z = [],; @z[0][$i] := $l;
    refused { @z[0][1] = 9 }, 'an element of a row';
    my $r = {}; $r<a> := $l;
    refused { $r<a> = 9 }, 'an element of a hash in a scalar';
    class L is Array { }; my $o = L.new; $o[0] := $l;
    try { $o[0] = 9 };
    class M is Hash { }; my $p = M.new; $p<a> := $l;
    try { $p<a> = 9 };
    is $l, 5, 'an Array or a Hash subclass leaves the variable alone';
}
{
    my $v = 1; my $w := 2; my %z; %z<a b> := ($v, $w);
    %z<a> = 5; is $v, 5, 'a slice binds the container of a variable';
    refused { %z<b> = 6 }, '... and the value of a bound one';
    is $w, 2, '... which stays';
    my @z;
    for 1, 2 { @z[$_] := $_ }
    refused { @z[1] = 5 }, 'an element bound to the topic of a loop over values';
}
{
    my $v = 1; my $w = 2; my @z; @z[1] := ($v, $w);
    is-deeply @z[1].List, (1, 2), 'one element takes the whole list';
    @z[1][0] = 5; is $v, 5, '... with its containers';
    refused { @z[1] = 9 }, '... and it';
    @z[0] := ($v,); is @z[0].elems, 1, 'a list of one item too';
    my $i = 3; my @y = [],; @y[0][$i] := ($v, $w);
    is @y[0][3].elems, 2, '... in a row too';
}
{
    my @v = 1, 2;
    sub f(\v) { my $y; $y := v; $y = 9 }
    refused { f(@v) }, 'a variable rebound to a \v that names an array';
    class D { has $.y; method s(\v) { $!y := v; $!y = 9 } }
    refused { D.new.s(@v) }, '... an attribute too';
    is @v, (1, 2), '... and the array keeps its elements';
    sub g(\v) { my $y; $y := v; $y = 9 }
    my $w = 1; g($w); is $w, 9, '... but a \v that names a scalar is written';
}

done-testing;
