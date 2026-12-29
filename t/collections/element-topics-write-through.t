use Test;

# A topic or an alias that stands for one element writes to that element,
# whatever spells the subscript.

plan 33;

sub list-of { state @a = 3, 1, 2; @a }

{
    my @a = [3, 1], [2, 5];
    given (@a[0][0]) { $_ = 9 }
    is-deeply @a, [[9, 1], [2, 5]], 'given with parentheses';
    for (@a[0][0]) { $_ = 8 }
    is-deeply @a, [[8, 1], [2, 5]], 'for with parentheses';
    for @a[0][0, 1] { $_++ }
    is-deeply @a, [[9, 2], [2, 5]], 'for over a nested slice';
}
{
    my @a = 3, 1, 2;
    with @a[1] { $_ = 9 }
    is-deeply @a, [3, 9, 2], 'with';
    with @a[1] -> $v is rw { $v = 8 }
    is-deeply @a, [3, 8, 2], 'with and an `is rw` parameter';
    if @a[1] -> $v is rw { $v = 7 }
    is-deeply @a, [3, 7, 2], 'if and an `is rw` parameter';
    $_ = 6 with @a[1];
    is-deeply @a, [3, 6, 2], 'the statement modifier';
    .++ given @a[1];
    is-deeply @a, [3, 7, 2], 'given as a statement modifier';
}
{
    my \a = my @ = 3, 1, 2;
    given a[0] { $_ = 9 }
    is-deeply a, [9, 1, 2], 'given on a sigilless array';
    with a[0] { $_ = 8 }
    is-deeply a, [8, 1, 2], 'with';
    for a[0, 1] { $_++ }
    is-deeply a, [9, 2, 2], 'for over its slice';
    { temp a[0] = 5; is a[0], 5, 'temp stores' }
    is a[0], 9, '... and restores';
    { let a[0] = 5; Nil }
    is a[0], 9, 'let restores';
}
{
    my \h = my % = a => 1, b => 2;
    for h<a b> { $_++ }
    is-deeply h, { a => 2, b => 3 }, 'for over a slice of a sigilless hash';
    { temp h<a> = 5; is h<a>, 5, 'temp stores' }
    is h<a>, 2, '... and restores';
}
{
    given list-of()[0] { $_ = 9 }
    is list-of()[0], 9, 'given on an element of what a routine returned';
    for list-of()[0, 1] { $_++ }
    is-deeply list-of(), [10, 2, 2], 'for over a slice of it';
    { temp list-of()[0] = 5; is list-of()[0], 5, 'temp stores' }
    is list-of()[0], 10, '... and restores';
}
{
    my @a = 3, 1, 2;
    dies-ok { given @a[0, 1] { $_ = 9 } }, 'the topic of a slice is a value';
    dies-ok { with @a[0, 1] { $_ = 9 } }, '... under with as well';
    is-deeply @a, [3, 1, 2], '... so nothing is written';
}
{
    my %h;
    { $_ = 9 }(%h<z><y>);
    is-deeply %h, { z => { y => 9 } }, 'a bare block creates a missing nested element';
    my $f = -> $x is rw { $x = 8 };
    $f(%h<z><w>);
    is %h<z><w>, 8, 'a pointy block in a scalar';
    $f.(%h<q><r>);
    is %h<q><r>, 8, '... called with a dot';
    my $r = -> \x { x = 5 };
    $r(%h<a><b>);
    is %h<a><b>, 5, 'a sigilless parameter';
    my @a;
    { $_ = 9 }(@a[1][2]);
    is @a[1][2], 9, 'a missing nested array element';
    my %n;
    my $read = -> $x is raw { 1 };
    $read(%n<a><b>);
    is %n.elems, 0, 'a block that does not write creates nothing';
}
{
    my %log;
    my class Store {
        has %.h handles <EXISTS-KEY>;
        method AT-KEY($k) is raw { %log{$k}++; %!h{$k} }
    }
    my class Sub is Store { method AT-KEY($k) is raw { nextsame } }
    my $s = Sub.new;
    $s<x><y> = 1;
    is-deeply $s.h, { x => { y => 1 } }, 'a nested store through an AT-KEY that ends in nextsame';
    $s<x><y>++;
    is $s.h<x><y>, 2, '... and a step';
    ok %log<x>, "... ask the parent's method";
}
