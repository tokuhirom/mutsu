use v6;
use Test;

# What the built-in methods make of a list, a pair, a block or a type object
# where they read a number, a string or code (#25115).

plan 9;

subtest 'tree by a list of levels' => {
    plan 4;
    my \nested = (1, (2, (3, 4)));
    is-deeply nested.tree((1, 2)), nested.tree(2), 'a List counts its elements';
    is-deeply nested.tree([1]), nested.tree(1), 'an Array';
    is-deeply nested.tree("2"), nested.tree(2), 'a string';
    is-deeply nested.tree(1..2), nested.tree(2), 'a Range';
}

subtest 'subscript protocol of a type object' => {
    plan 4;
    my class A { }
    is-deeply A.AT-KEY('a'), Any, 'AT-KEY';
    is-deeply A.EXISTS-KEY('a'), False, 'EXISTS-KEY';
    is-deeply Order.AT-KEY('a'), Any, 'AT-KEY of an enum';
    is-deeply Order.EXISTS-KEY('a'), False, 'EXISTS-KEY of an enum';
}

subtest 'binding into what has no elements to bind' => {
    plan 5;
    throws-like { 5.BIND-POS(0, 1) }, X::Bind, 'BIND-POS';
    throws-like { (1, 2).BIND-POS(0, 1) }, X::Bind, 'BIND-POS of a List';
    throws-like { 5.BIND-KEY('a', 1) }, X::Bind, message => 'Cannot bind to Int', 'BIND-KEY';
    throws-like { [1, 2].BIND-KEY(0, 1) }, X::Bind, message => 'Cannot bind to Array',
        'BIND-KEY of an Array';
    is-deeply ().STORE((1, 2)), (), 'STORE to an empty List';
}

subtest 'a Match in the reductions' => {
    plan 5;
    "abc" ~~ /(a)(b)/;
    is $/.reduce(&infix:<~>).Str, 'ab', 'reduce has one item';
    is-deeply $/.produce({ $^a ~ $^b }).map(*.Str).List, ('ab',), 'produce too';
    is-deeply $/.collate.map(*.Str).List, <a b>.map(*.Str).List, 'collate reads the captures';
    "12" ~~ /(.)(.)/;
    is $/.sum, 3, 'sum adds the captures';
    is-deeply \(1, 2).reduce(&infix:<+>), 2, "a Capture is one item";
}

subtest 'a type object that is asked for elements' => {
    plan 4;
    throws-like { Int.skip((a => 1)) }, X::Multi::NoMatch, 'skip by a pair';
    throws-like { Int.sort((a => 1)) }, X::Multi::NoMatch, 'sort by a pair';
    is-deeply Int.sort({ 1 }).List, (Int,), 'sort by a block';
    my class A { method skip($) { 9 }; method sort($) { 8 } }
    is-deeply (A.skip((a => 1)), A.sort(3)), (9, 8), 'methods of the class itself';
}

subtest 'the type object of a hash against a pair' => {
    plan 5;
    nok Hash ~~ (a => 1), 'it has no such element';
    ok Hash ~~ (a => Any), 'the element is undefined';
    my class H is Hash { }
    nok H ~~ (a => 1), 'a subclass';
    is-deeply Hash.first((a => 1)), Nil, 'first';
    is-deeply Hash.grep((a => 1)).List, (), 'grep';
}

subtest 'Instant.from-posix of a Complex' => {
    plan 3;
    throws-like { Instant.from-posix(5+0i) }, Exception, message => /'cannot unbox'/, 'a number';
    throws-like { Instant.from-posix("5+0i") }, Exception, message => /'cannot unbox'/, 'a string';
    is Instant.from-posix("5").to-posix[0], 5, 'a string of an Int';
}

subtest 'a scale that is no number' => {
    plan 3;
    throws-like { "5".round({ 1 }) }, X::Coerce::Impossible, 'a block';
    throws-like { "5".round(*) }, X::Coerce::Impossible, 'a Whatever';
    is "5".round((1, 2)), 6, 'a list counts its elements';
}

subtest 'methods that need a variable or an encoding' => {
    plan 9;
    throws-like { 5.subst-mutate("5", "6") }, X::Parameter::RW, 'subst-mutate of a literal';
    throws-like { (1, 2).subst-mutate("1", "2") }, X::Parameter::RW, 'of a List';
    my $x = 5;
    $x.subst-mutate("5", "6");
    is $x, 6, 'of a variable';
    $x = (1, 2);
    is $x.subst-mutate("1", "5"), "1", 'of a List in a variable';
    is-deeply $x, "5 2", '... stores the string';
    my @a = 1, 2;
    throws-like { @a.subst-mutate("1", "5") }, X::Parameter::RW, 'of an array';
    is-deeply @a, [1, 2], '... keeps it';
    throws-like { Str.encode((1, 2)) }, X::Multi::NoMatch, 'Str.encode by a list';
    throws-like { Str.encode(5) }, X::Multi::NoMatch, 'Str.encode by a number';
}
