use Test;

# What a variable, an array and a coercion do with a subset of a list type, of
# a definite type, and with a subset or enum whose name another one has.
plan 47;

{
    my subset Row of Array;
    my Row @rows = [1], [2, 3];
    is @rows.elems, 2, 'an array is one element of a subset of Array';
    is @rows[1].elems, 2, '... and stays an array';
    my Row @nested = [[1], [2]];
    is @nested.elems, 2, '... also from an array of arrays';
    throws-like { my Row @bad = [1, 2] }, X::TypeCheck::Assignment,
        '... and its elements are no rows';
}
{
    my subset NoInt where * !~~ Int;
    my NoInt @a = [1], [1];
    is @a.elems, 2, 'a subset of Any takes an array of what it refuses';
    throws-like { my NoInt @b = [1, 2] }, X::TypeCheck::Assignment, '... but not that itself';
}
{
    my subset Many of List;
    my Many @a = (1, 2), (3, 4);
    is @a.elems, 2, 'a subset of List';
    my Iterable @i = [1], (2, 3);
    is @i.elems, 2, 'an array of Iterable';
    my Int @shaped[2;2] = (1, 2), (3, 4);
    is @shaped[1;0], 3, 'the rows of a shaped array are read';
    throws-like { my Int @b = [1], [2] }, X::TypeCheck::Assignment, 'an array is no Int';
}

my subset Even of Int:D where * %% 2;
{
    my Even $x = 2;
    $x = Nil;
    ok $x === Even, 'Nil resets a variable of a subset of Int:D';
    my Even $y = Nil;
    ok $y === Even, '... also in the declaration';
    my Even @a = Nil;
    ok @a[0] === Even, '... and in an array';
    my Even ($p, $q) = 2, Nil;
    ok $q === Even, '... and in a list of variables';
    class Holder { has Even $.v is rw }
    my $h = Holder.new(v => 2);
    $h.v = Nil;
    ok $h.v === Even, '... and in an attribute';
    throws-like { my Int:D $d = 1; $d = Nil }, X::TypeCheck::Assignment, 'Int:D refuses Nil';
    throws-like { $x = 3 }, X::TypeCheck::Assignment, 'the subset still checks a value';
}
is Even("4"), 4, 'a subset of Int:D coerces as Int does';
is Even(""), 0, '... an empty string';
is Even([1, 2]), 2, '... and an array';
throws-like { Even("3") }, X::Coerce::Impossible, '... and checks the result';

{
    my subset Small of Int where * < 5;
    throws-like { Small.CREATE }, Exception, message => /'cannot create an instance'/,
        'a subset has no instances to CREATE';
    throws-like { Small.zork }, X::Method::NotFound, message => /"type 'Small'"/,
        'a missing method is missing on the subset';
    throws-like { for 7 -> Small $x { } }, X::TypeCheck::Binding::Parameter,
        message => /^ 'Constraint type check failed'/, 'a `where` that refuses a loop value';
    throws-like { for "a" -> Small $x { } }, X::TypeCheck::Binding::Parameter,
        message => /^ 'Type check failed'/, 'a loop value of another type';
    throws-like { Small.max }, X::Multi::NoMatch, '.max needs an instance';
}
{
    my class Plain { has $.x }
    my subset Fancy of Plain;
    throws-like { Fancy.new(x => 3) }, Exception, message => /'cannot create an instance'/,
        'a subset of a class makes no objects';
    throws-like { Fancy.new(3) }, X::Constructor::Positional, message => /"'Fancy'"/,
        '... and refuses a positional first';
}

# Another declaration has the name already.
{ my enum Color <red green> }
{
    my enum Color <blue white>;
    sub f(Color() $c) { $c }
    is f(1).key, 'white', 'a coercion parameter finds the enum of its scope';
    is f(blue).key, 'blue', '... and takes a member as it is';
    my Color() $v = 0;
    is $v.key, 'blue', '... a coercion variable too';
}
{ my subset Part of Int }
{
    my subset Part of Str;
    sub f(Part() $c) { $c }
    is-deeply f(5), "5", 'a coercion parameter finds the subset of its scope';
}

# `Int()` is `Int(Any)`.
{
    sub f(Int() $x) { $x }
    throws-like { f(Mu) }, X::TypeCheck::Binding::Parameter, message => /'Int(Any)'/,
        'a coercion parameter does not take Mu';
    throws-like { -> Str() $x { $x }(Mu) }, X::TypeCheck::Binding::Parameter,
        '... in a pointy block';
    is f("3"), 3, '... and takes a Str';
    sub g(Int(Mu) $x) { $x }
    is (quietly g(Mu)), 0, 'a written source type is asked instead';
}

# `undefine` leaves the default of the variable.
{
    my Int $i = 3;
    undefine $i;
    ok $i === Int, 'undefine of a typed variable';
    my Int $d is default(7) = 3;
    undefine $d;
    is $d, 7, '... with a default';
    my Mu $m = 3;
    undefine $m;
    ok $m =:= Mu || $m.^name eq 'Mu', '... of type Mu';
    my $u = 3;
    undefine $u;
    ok $u === Any, '... untyped';
    my Even $e = 2;
    undefine $e;
    ok $e === Even, '... of a subset';
    {
        undefine temp $i;
        ok $i === Int, '... and temporarily';
    }
    my Int $j = 3;
    {
        undefine temp $j;
        ok $j === Int, '... inside the block';
    }
    is $j, 3, '... and back after it';
    sub clear(Int $x is rw) { undefine $x }
    clear($j);
    ok $j === Int, '... through an `is rw` parameter';
}
{
    my Mu $m = 3;
    my $r = ($m = Nil);
    is $m.^name, 'Mu', 'Nil resets a Mu variable inside an expression';
    is $m.defined, False, '... to the type object';
}
