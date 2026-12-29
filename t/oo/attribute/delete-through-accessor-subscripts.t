use Test;

# `$obj.attr[...]:delete` removes the elements the subscript names, slices and
# computed indices included.

plan 17;

class C {
    has @.a = 3, 1, 2;
    has %.h = a => 1, b => 2, c => 3;
    method own-slice { @!a[0, 1]:delete }
    method self-slice { self.a[0, 1]:delete }
}

{
    my $o = C.new;
    is-deeply $o.a[0, 1]:delete, (3, 1), 'a list of indices answers the removed elements';
    is $o.a.elems, 3, '... and leaves the length alone';
    is $o.a[2], 2, '... and the element it does not name';
    nok $o.a[0]:exists, '... and removes the first';
}
{
    my $o = C.new;
    is $o.a[*-1]:delete, 2, 'an index from the end';
    is-deeply $o.a, [3, 1], '... shortens the array';
    is-deeply $o.a[*]:delete, (3, 1), 'the whole array';
    is $o.a.elems, 0, '... leaves it empty';
}
{
    my $o = C.new;
    is-deeply $o.h<a b>:delete, (1, 2), 'a list of keys';
    is-deeply $o.h, { c => 3 }, '... removes these keys only';
    is-deeply $o.h<c>:delete:p, (c => 3), 'a key with :p';
    is $o.h.elems, 0, '... removes it';
}
{
    my $o = C.new;
    my @keys = <a b>;
    $o.h{@keys}:delete;
    is-deeply $o.h, { c => 3 }, 'keys in a variable';
}
is-deeply C.new.own-slice, (3, 1), 'the attribute itself';
is-deeply C.new.self-slice, (3, 1), 'its accessor on self';
{
    my $o = C.new;
    with $o { .h<b c>:delete }
    is-deeply $o.h, { a => 1 }, 'an accessor of the topic';
}
{
    my class D {
        method DELETE-KEY($k) { "key $k" }
        method DELETE-POS($k) { "pos $k" }
    }
    my class E { has $.d = D.new }
    is-deeply (E.new.d<a>:delete, E.new.d[3]:delete), ('key a', 'pos 3'), "the object's own methods";
}
