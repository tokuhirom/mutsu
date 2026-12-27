use Test;

# The elements of `*@x is raw`, `**@x is raw`, `+@x is raw` and `+x` are the
# containers of all the arguments, elements of arrays and hashes included.

plan 12;

{
    sub f(*@x is raw) { $_ += 5 for @x }
    my @a = 1, 2;
    f(@a[0], @a[1]);
    is-deeply @a, [6, 7], '*@x is raw: every element argument is written';
    my &g = &f;
    g(@a[0], @a[1]);
    is-deeply @a, [11, 12], '... through a `&` variable';
    my %h;
    sub set(*@x is raw) { $_ = 3 for @x }
    set(%h<a>, %h<b>);
    is-deeply %h, {:a(3), :b(3)}, '... entries that did not exist';
}

{
    sub f(**@x is raw) { $_ += 5 for @x }
    my @a = 1, 2;
    f(@a[0], @a[1]);
    is-deeply @a, [6, 7], '**@x is raw';
}

{
    sub f(+@x is raw) { $_ += 5 for @x }
    my @a = 1, 2;
    f(@a[0], @a[1]);
    is-deeply @a, [6, 7], '+@x is raw';
}

{
    sub f(+x) { $_ += 5 for x }
    my ($p, $q) = 1, 2;
    f($p, $q);
    is-deeply ($p, $q), (6, 7), '+x writes variables';
    f($p);
    is $p, 11, '... a lone one';
    my @a = 1, 2;
    f(@a[0], @a[1]);
    is-deeply @a, [6, 7], '... elements';
    f(@a);
    is-deeply @a, [11, 12], '... the elements of a lone array';
    sub r($v) { f($v, 1) }
    dies-ok { r(1) }, '... and refuses a readonly parameter';
    my class A { method m(+x) { $_ += 5 for x } }
    A.m(@a[0], @a[1]);
    is-deeply @a, [16, 17], '... in a method';
    sub count(+x) { x.elems }
    my %h;
    count(%h<a>, %h<b>);
    is %h.elems, 0, 'an entry that is not written is not made';
}
