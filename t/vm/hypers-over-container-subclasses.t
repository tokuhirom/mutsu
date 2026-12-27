use Test;

# A hyper operator over an object of a class derived from Array, List, Hash or
# Map walks what the object stores and answers an object of the same class.

plan 9;

subtest 'a class that is an Array' => {
    my class P is Array { method foo { 9 } }
    my $o = P.new(1, 2);
    is-deeply $o>>.succ.List, (2, 3), 'a method call';
    is $o>>.succ.^name, 'P', '... answers an object of the class';
    is-deeply (-«$o).List, (-1, -2), 'a prefix operator';
    is-deeply ($o »+« $o).List, (2, 4), 'an infix with two objects';
    is ($o »+« $o).^name, 'P', '... answers an object of the class';
    is-deeply ($o >>+>> 1).List, (2, 3), 'an infix with a number on the right';
    is-deeply (2 <<*<< $o).List, (2, 4), '... and on the left';
    $o>>++;
    is-deeply $o.List, (2, 3), 'a step changes the elements';
    $o >>+=>> 3;
    is-deeply $o.List, (5, 6), 'so does an assignment operator';
    is $o.^name, 'P', '... which keeps the class';
}

subtest 'a class that is a Hash' => {
    my class H is Hash { }
    my $o = H.new((a => 1));
    is $o>>.succ<a>, 2, 'a method call';
    is $o>>.succ.^name, 'H', '... answers an object of the class';
    is (-«$o)<a>, -1, 'a prefix operator';
    is ($o »+« $o)<a>, 2, 'an infix with two objects';
    $o>>++;
    is $o<a>, 2, 'a step changes the values';
    $o »+=» 3;
    is $o<a>, 5, 'so does an assignment operator';
    is $o.^name, 'H', '... which keeps the class';
}

subtest 'a class that is a List' => {
    my class L is List { }
    my $o = L.new(1, 2);
    is $o>>.succ.^name, 'L', 'a method call answers an object of the class';
    is-deeply ($o »+« $o)[1], 4, 'an infix';
    dies-ok { $o>>++ }, 'its elements cannot be stepped';
}

subtest 'variables of such a class' => {
    my class P is Array { }
    my @o := P.new(1, 2, 3);
    @o >>+=>> 1;
    is-deeply @o.List, (2, 3, 4), 'an assignment operator';
    is @o.^name, 'P', '... keeps the class';
    @o>>.=succ;
    is-deeply @o.List, (3, 4, 5), 'a method assignment';
}

subtest 'objects inside a list' => {
    my class P is Array { method foo { 9 } }
    my @a = P.new(1, 2), 3;
    is-deeply @a>>.succ[0].List, (2, 3), 'a method walks into the object';
    is @a>>.succ[1], 4, '... and into the rest';
    my class H is Hash { }
    my @h = H.new((a => 1)), H.new((b => 2, c => 3));
    is-deeply @h».elems, (1, 2), 'a nodal method sees the whole object';
    is-deeply @h[0..0]».keys[0].List, ('a',), '... keys, too';
}

subtest 'objects that iterate' => {
    my class P does Iterable { has @.v = 10, 20; method iterator { @!v.iterator } }
    my $o = P.new;
    is-deeply $o>>.succ, (11, 21), 'a method call';
    is-deeply -«$o, (-10, -20), 'a prefix operator';
    $o>>++;
    is-deeply $o.v, [11, 21], 'a step changes the elements in their containers';
    my class Q does Iterable { method iterator { (1, 2).iterator } }
    dies-ok { my $q = Q.new; $q>>++ }, 'bare values cannot be stepped';
}

subtest 'objects that are Positional only' => {
    my class P does Positional { has @.v handles <AT-POS iterator elems list> = 10, 20 }
    my $o = P.new;
    is-deeply $o>>.succ, (11, 21), 'a method call';
    is-deeply ($o >>+>> 1).List, (11, 21), 'an infix';
    is any($o).raku, 'any(10, 20)', 'a junction has the elements';
}

subtest 'an object that is one item' => {
    my class A { method Numeric { 5 }; method Str { 's' }; method Bool { False } }
    is -«A.new, -5, 'prefix:<-> asks Numeric';
    is ~«A.new, 's', 'prefix:<~> asks Str';
    is !«A.new, True, 'prefix:<!> asks Bool';
    my class B { method Str { 's' } }
    my multi prefix:<~>(B $) { 'own' }
    is (~«(B.new, B.new)), 'own own', "an operator of the program takes the object";
}

subtest 'inside the class and inside closures' => {
    my class V is Array {
        method add($o) { self »+« $o }
        method norm { sqrt [+] self »**» 2 }
    }
    my $v = V.new(3, 4);
    is $v.norm, 5, 'self is walked';
    my &f = { $v.add($v) };
    is f().^name, 'V', 'the class is kept';
    is f().norm, 10, '... with its methods';
}
