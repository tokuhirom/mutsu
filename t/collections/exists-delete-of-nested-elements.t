use v6;
use Test;

# `CONTAINER[INDEX]:exists:delete` removes from CONTAINER itself, evaluates it
# once, and shortens an array whose last element goes, as `:delete` alone does.

plan 24;

{
    my %h = a => [1, 2, 3];
    is-deeply (%h<a>[*-1]:exists:delete), True, 'the last element by *-1';
    is-deeply %h<a>, [1, 2], '... is gone';
    is-deeply (%h<a>[1]:delete:exists), True, 'the last element by its index';
    is-deeply %h<a>, [1], '... is gone';
    is-deeply (%h<a>[0, 5]:exists:delete:kv), (0, True), 'a slice with :kv';
    is %h<a>.elems, 0, '... leaves nothing';
}
{
    my %h = a => [1, 2, 3];
    %h<a>[1]:delete;
    is %h<a>.elems, 3, 'a hole in the middle';
    %h<a>[2]:exists:delete;
    is-deeply %h<a>, [1], '... goes with the elements after it';
    %h<a> = [1, 2, 3];
    is-deeply (%h<a>[*]:exists:delete), (True, True, True), 'every element';
    is %h<a>.elems, 0, '... is gone';
}
{
    my @a = [1, 2, 3],;
    @a[0][2]:exists:delete;
    is-deeply @a, [[1, 2],], 'an array in an array';
    my class C { has @.a }
    my $c = C.new(a => (1, 2, 3));
    is-deeply ($c.a[2]:exists:delete), True, 'an array of an attribute';
    is-deeply $c.a, [1, 2], '... is shorter';
}
{
    my $calls = 0;
    my %h = a => [1, 2], b => {x => 1};
    sub key($k) { $calls++; $k }
    is-deeply (%h{key 'a'}[1]:exists:delete), True, 'a computed key';
    is $calls, 1, '... is evaluated once';
    is-deeply (%h{key 'b'}{key 'x'}:exists:delete:p), (x => True), 'two of them';
    is $calls, 3, '... are evaluated once each';
    my @a = 1, 2;
    sub list-of { $calls++; @a }
    $calls = 0;
    list-of()[0]:exists:delete;
    is $calls, 1, 'a call is made once';
    nok @a[0]:exists, '... and its container loses the element';
}
{
    my %h;
    is-deeply (%h<a><b>:exists:delete), False, 'nothing there';
    is %h.elems, 0, '... and nothing made';
    my %d = a => {b => 1};
    my $delete = False;
    is-deeply (%d<a><b>:exists:delete($delete)), True, ':delete(False)';
    is-deeply %d<a><b>, 1, '... keeps the element';
    is-deeply (%d<a><b>:!exists:delete), False, ':!exists:delete';
}
