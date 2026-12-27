use Test;

# `temp` / `let` over an element or an attribute is an expression that answers
# what it assigned, and it evaluates each subscript once.

plan 30;

class C { has $.a is rw = 5; has $.ro = 5; has @.list is rw = 5, 6 }

{
    my %h = a => 1;
    {
        is (temp %h<a> = 3), 3, 'temp of a hash element';
        is %h<a>, 3, '... which is assigned';
    }
    is %h<a>, 1, '... and restored';
    { is (temp %h<a>), 1, 'without a value' }
    { is (let %h<a> = 4), 4, 'let'; True }
    is %h<a>, 4, '... which keeps the new value';
    sub f { temp %h<a> = 7 }
    is f(), 7, 'the value of a routine';
    is %h<a>, 4, '... and restored';
}
{
    my @a = 1, 2;
    { my $v = (temp @a[0] = 3); $v++; is $v, 4, 'an array element, in a variable' }
    is-deeply @a, [1, 2], '... and restored';
    { is (temp @a[*-1] = 9), 9, 'counted from the end' }
    is-deeply @a, [1, 2], '... and restored';
}
{
    my $o = C.new;
    { is (temp $o.a = 3), 3, 'an attribute'; is $o.a, 3, '... assigned' }
    is $o.a, 5, '... and restored';
    { is (temp $o.a), 5, 'without a value'; $o.a = 8 }
    is $o.a, 5, '... and restored';
    { is-deeply (temp $o.list = 1, 2), [1, 2], 'an array attribute' }
    is-deeply $o.list, [5, 6], '... and restored';
    throws-like { temp $o.ro = 3 }, X::Localizer::NoContainer, 'a readonly attribute';
}
{
    my @a = 1, 2, 3;
    my $i = 0;
    { temp @a[$i++] = 9; is-deeply @a, [9, 2, 3], 'a subscript with a side effect' }
    is $i, 1, '... runs once';
    is-deeply @a, [1, 2, 3], '... and its element is restored';
    my %h;
    my $n = 0;
    sub key { $n++; 'k' }
    { temp %h{key}[$n] = 1; is-deeply %h<k>[1], 1, 'a new path' }
    is $n, 1, '... whose subscripts run once';
    my @o = C.new, C.new;
    $i = 0;
    { temp @o[$i++].a = 1; is @o[0].a, 1, 'an element\'s attribute' }
    is $i, 1, '... whose subscript runs once';
    is-deeply @o».a, [5, 5], '... and restored';
}
{
    my %h = a => 1;
    sub fails { let %h<a> = 3; Nil }
    fails;
    is %h<a>, 1, 'let in a routine that fails';
    sub tail { let %h<a> = Any }
    tail;
    is %h<a>, 1, '... or whose value is undefined';
}
