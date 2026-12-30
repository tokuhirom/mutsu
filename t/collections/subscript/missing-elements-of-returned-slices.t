use Test;

# A slice that a routine answers hands out the containers of its elements. An
# element that is not there is read when a method, a reduction or an operator
# wants its value.

plan 53;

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

{
    my %h is default(7) = a => 3;
    sub f { %h<a c> }
    is-deeply f().map(*.defined).List, (True, True), '.map(*.defined)';
    is-deeply f().grep(*.defined).List, (3, 7), '.grep(*.defined)';
    is-deeply f().first(!*.defined), Nil, '.first(!*.defined)';
    is-deeply (f() Z// 8, 9).List, (3, 7), 'Z//';
    is-deeply (f() Z&& 1, 2).List, (1, 2), 'Z&&';
    is-deeply (f() X// 1).List, (3, 7), 'X//';
    is-deeply (f() X// 1 X// 2).List, (3, 7), 'X// of three operands';
    is-deeply cross(f(), (1,), :with(&[*])).List, (3, 7), 'cross with :with';
    sub typed($x, Int $y) { $y }
    is typed(|f()), 7, 'an argument for a typed parameter';
    multi cand($x, Str $y) { "s" }
    multi cand($x, Int $y) { "i$y" }
    is cand(|f()), 'i7', 'an argument that chooses a candidate';
    sub refined($x, $y where * > 5) { $y }
    is refined(|f()), 7, 'an argument for a where clause';
    is-deeply %h, (my % is default(7) = a => 3), 'none of them creates the element';
    sub written($x, $y is rw) { $y = 9 }
    written(|f());
    is-deeply (%h<c>, %h.elems), (9, 2), 'an is rw parameter does';
}

{
    my Int %h = a => 3;
    sub f { %h<a c> }
    sub typed($x, Int $y) { $y }
    is-deeply typed(|f()), Int, 'an element of a typed hash is of its type';
    sub defined-only($x, Int:D $y) { $y }
    dies-ok { defined-only(|f()) }, 'but not defined';
}

{
    my %h = a => 3;
    sub f { %h<a c> }
    is-deeply (f() Z=> 1, 2)[1].key, Any, 'the key of Z=> is the type object';
    f() Z+= 1, 2;
    is-deeply %h, {a => 4, c => 2}, 'Z+= creates the element';
}

# A block that captures a variable bound to such an element still writes it.
{
    sub inc($v is rw) { $v++ }
    my %h;
    my $x := %h<k>;
    my &c = { my $q := $x<a>; $q = 5 };
    c();
    is-deeply %h, %(k => {a => 5}), 'an element below it, bound in a closure';
    %h = ();
    my $y := %h<k>;
    (1,).map({ my $q := do { $y }; $q = 5 }).eager;
    is-deeply %h, %(k => 5), 'do { $y } bound in a .map block';
    %h = ();
    my $z := %h<k>;
    (1,).map({ (do { $z }) = 2 }).eager;
    is-deeply %h, %(k => 2), 'an assignment to do { $z }';
    %h = ();
    my $w := %h<k>;
    (1,).map({ inc(do { $w }); 1 }).eager;
    is-deeply %h, %(k => 1), 'an is rw argument';
    my @a;
    my $e := @a[1];
    my &d = { my $q := $e[0]; $q = 5 };
    d();
    is-deeply @a[1], [5], 'an array element';
}
{
    my %h is default(7) = a => 3;
    sub f { %h<a c> }
    my &defined = { $_.defined };
    is-deeply f().map(&defined).List, (True, True), 'a block kept in a variable';
    is-deeply zip(f(), f(), :with(&[*])).List, (9, 49), 'zip with :with';
}
