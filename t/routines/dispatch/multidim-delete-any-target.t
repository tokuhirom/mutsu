use v6.e.PREVIEW;
use Test;

# `:delete` on a multi-dimensional subscript deletes from whatever is
# subscripted: an attribute, an element, a sigilless name, a method's result or
# the topic, not only a variable. It used to do nothing at all (#24049).

plan 31;

sub nested { a => { b => 1, c => 2 }, z => { b => 3 } }

{
    my %x = q => %(nested);
    is %x<q>{"a"; "b"}:delete, 1, 'an element of a hash';
    is-deeply %x<q><a>, { c => 2 }, 'it is gone';
    my @a = [[1, 2], [3, 4]],;
    is @a[0][1; 0]:delete, 3, 'an element of an array';
    nok @a[0][1; 0]:exists, 'it is gone';
}
{
    my class A {
        has %.h;
        has @.a;
        method private { %!h{"a"; "b"}:delete }
        method public { %.h{"a"; "c"}:delete }
        method array { @!a[0; 1]:delete }
    }
    my $o = A.new(h => %(nested), a => ([1, 2], [3, 4]));
    is $o.private, 1, 'a private attribute';
    is $o.public, 2, 'an attribute by its accessor';
    is-deeply $o.h<a>, {}, 'both are gone';
    is $o.h{"z"; "b"}:delete, 3, 'the result of a method';
    is-deeply $o.h<z>, {}, 'it is gone';
    is $o.array, 2, 'an array attribute';
    is $o.a[0].elems, 1, 'it is gone';
}
{
    my %h = nested;
    my sub gone(\g) { g{"a"; "b"}:exists:delete }
    ok gone(%h), ':exists:delete of a sigilless parameter';
    is-deeply %h<a>, { c => 2 }, 'it is gone';
    my \s = %h;
    is-deeply (s{"a"; "c"}:delete:kv), (("a", "c"), 2), ':delete:kv of a sigilless name';
    is-deeply %h<a>, {}, 'it is gone';
    is-deeply (s{*; "b"}:k:delete).List, (("z", "b"),), ':k:delete with a *';
    is-deeply %h<z>, {}, 'it is gone';
}
{
    my %h = nested;
    given %h {
        is .{"a"; "b"}, 1, 'the topic reads through both dimensions';
        ok (.{"a"; "b"}:exists), ':exists on the topic';
        is .{"a"; "b"}:delete, 1, ':delete on the topic';
        is .{"z", "a"}.elems, 2, 'a comma still makes a slice';
        is $_{"a"; "c"}:delete, 2, 'the topic by its name';
    }
    is-deeply %h, { a => {}, z => { b => 3 } }, 'only those two are gone';
}
{
    my %h = nested;
    my $kept = { %h{"a"; "b"}:delete };
    is $kept(), 1, 'a variable that a closure holds';
    is-deeply %h<a>, { c => 2 }, 'it is gone';
    my \h = %h;
    is h{|| <a c>}, 2, '{||path} of a sigilless name';
    is (h{**}:v).sort, (2, 3), '{**} of a sigilless name';
    is (h{|| <a c>}:delete), 2, '{||path}:delete of a sigilless name';
}
{
    my %t = A => { B => 1 }, J => 7;
    my @values = %t.map({ .value });
    is (%t{**}:k).sort, <B J>, '{**} goes into a hash whose entries were read as pairs';
    my @a = [[1, 2], [3, 4]], [[5, 6], [7, 8]];
    my &two = -> $n { 0, 1 };
    is @a[(1, 2); &two; (0, 1)].elems, 8, 'a block names its indices also below a row that is not there';
    is-deeply @a[2; &two; 0], Any, 'a missing element, with single indices only';
}
