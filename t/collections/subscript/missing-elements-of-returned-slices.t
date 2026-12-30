use Test;

# A slice that a routine answers hands out the containers of its elements. An
# element that is not there is read when a method, a reduction or an operator
# wants its value.

plan 29;

{
    my %h = a => 1;
    sub f { %h<a c> }
    is-deeply f()».defined, (True, False), 'a missing element is undefined to a hyper method';
    is-deeply (quietly f()».Str), ('1', ''), 'and has no text';
    is-deeply (quietly f()».Int), (1, 0), 'and no number';
    is-deeply (f(),)».defined, ((True, False),), 'nor in a nested list';
    is-deeply %h, {a => 1}, 'reading creates nothing';
}

{
    my %h is default(7) = a => 1;
    sub f { %h<a c> }
    is ([+] f()), 8, '[+] reads the default';
    is ([max] f()), 7, '[max]';
    is-deeply ([\+] f()).List, (1, 8), '[\+]';
    is f().sum, 8, '.sum';
    is (sum f()), 8, 'sum';
    is (max f()), 7, 'max';
    is (max |f()), 7, 'max of the elements as arguments';
    is (min f()), 1, 'min';
    is max(f(), :by(-*)), 1, 'max with :by';
    is f().reduce(&max), 7, '.reduce(&max)';
    is f().reduce(&infix:<->), -6, '.reduce(&infix:<->)';
    is-deeply f().produce(&[+]).List, (1, 8), '.produce';
    is-deeply f()».succ, (2, 8), 'a hyper method';
    is-deeply f()».&{ $_ + 1 }, (2, 8), 'a hyper call of a block';
    is-deeply (f(), f())».succ, ((2, 8), (2, 8)), 'a hyper method over nested lists';
    is-deeply -« f(), (-1, -7), 'a hyper prefix';
    is-deeply %h, (my % is default(7) = a => 1), 'reading creates nothing';
    f()».++;
    is-deeply (%h<a>, %h<c>, %h.elems), (2, 8, 2), 'a hyper step creates the element';
}

{
    my %h is default(7) = a => 1;
    sub f { %h<a c> }
    (f(), 1)[0]».++;
    is-deeply (%h<a>, %h<c>, %h.elems), (2, 8, 2), 'also in a nested list';
}

{
    my @a is default(7) = 1, 2;
    sub f { @a[0, 3] }
    is ([+] f()), 8, '[+] over a slice of an array';
    is-deeply f()».succ, (2, 8), 'a hyper method over it';
    is @a.elems, 2, 'the array has not grown';
}

{
    class C {
        has %.h is default(7) = a => 1;
        method m { %!h<a c> }
    }
    is-deeply C.new.m».succ, (2, 8), 'a hyper method over a slice of an attribute';
    is C.new.m.sum, 8, '.sum of one';
}
