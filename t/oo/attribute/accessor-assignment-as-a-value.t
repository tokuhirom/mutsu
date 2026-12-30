use Test;

# `$o.x = 5` as the last statement of a block or sub: its value is the
# attribute's container, and the attribute keeps working like any other
# afterwards, whichever way it is assigned.
plan 47;

class P {
    has $.x is rw = 1;
    has Int $.n is rw = 2;
    has $.d is rw is default(42) = 3;
    has $.r = 7;
    method set-x($v) { $!x = $v; self }
    method set-n($v) { $!n = $v; self }
    method seen()    { $!x }
}

{
    my $o = P.new;
    my &store = { $o.x = 5 };
    is store(), 5, 'the value of the block is the value stored';
    is $o.x, 5, 'and the attribute has it';
    store() for ^3;
    is $o.x, 5, 'also when the block runs again';
    $o.x = 6;
    is $o.x, 6, 'a later assignment is seen by the accessor';
    is $o.seen, 6, 'and inside the class';
    $o.set-x(8);
    is $o.x, 8, 'a store of a method is seen outside';
    is $o.set-x(9).set-x(10).x, 10, 'also in a chain';
    is store(), 5, 'and the block stores again';
    is $o.seen, 5, 'which the class sees';
}

{
    my $o = P.new;
    sub put($v) { $o.x = $v }
    is put($_), $_, "a sub returns the value $_" for 1, 'a', 2.5;
    my $got = put(3);
    $o.x = 4;
    is $got, 3, 'a variable given the result keeps its value';
    is $o.x, 4, 'when the attribute changes';
}

{
    my $o = P.new;
    my &store = { $o.x = 5 };
    store() = 11;
    is $o.x, 11, 'the result of a block can be assigned to';
    sub inc($v is rw) { $v++ }
    inc(store());
    is $o.x, 6, 'and passed to an is rw parameter';
    $o.x = 12;
    is $o.x, 12, 'after which the attribute takes a value';
    my $c := $o.x;
    $o.x = 13;
    is $c, 13, 'a variable bound to the accessor sees the store';
    $c = 14;
    is $o.x, 14, 'and the accessor sees the store of the variable';
    $o.set-x(15);
    is $c, 15, 'and so does the variable that of a method';
}

{
    my $o = P.new;
    my &store = -> $v { $o.n = $v };
    is store(4), 4, 'a typed attribute';
    dies-ok { store('no') }, 'checks its type in the block';
    is $o.n, 4, 'and keeps its value';
    dies-ok { $o.n = 'no'; 1 }, 'and outside after it';
    dies-ok { $o.set-n('no') }, 'and in a method';
    is $o.n, 4, 'and still has the value';
    store(5);
    is $o.n, 5, 'until a good one comes';
    $o.n = Nil;
    is-deeply $o.n, Int, 'Nil puts the type object back';
    store(6);
    is $o.n, 6, 'and the block stores again';
}

{
    my $o = P.new;
    my &store = -> \v { $o.d = v };
    store(4);
    is $o.d, 4, 'an attribute with a default';
    $o.d = Nil;
    is $o.d, 42, 'Nil gives the default';
    store(5);
    store(Nil);
    is $o.d, 42, 'in the block too';
}

{
    my $o = P.new;
    my &store = { $o.r = 5 };
    dies-ok { store() }, 'a readonly accessor refuses';
    dies-ok { store() }, 'every time';
    is $o.r, 7, 'and nothing is stored';
}

{
    my $o = P.new;
    my &store = -> $v { $o.x = $v };
    store([1, 2]);
    is $o.x.elems, 2, 'an array is one item';
    is +$o.x.list, 2, 'whose elements are there';
    my @src = 1, 2, 3;
    store(@src);
    push @src, 4;
    is $o.x.elems, 4, 'and is shared, not copied';
    $o.x = 1;
    is @src.elems, 4, 'a store after it leaves the array alone';
}

{
    my $o = P.new;
    my &store = { $o.x = 5 };
    store();
    my $c = $o.clone;
    $c.x = 6;
    is $o.x, 5, 'a clone does not share the container';
    is $c.x, 6, 'and has its own value';
    $o.x = 7;
    is $c.x, 6, 'which the first object leaves alone';
}

{
    my @o = P.new xx 3;
    my &store = -> $o, $v { $o.x = $v };
    store(@o[$_], $_ * 10) for ^3;
    is-deeply @o.map(*.x).List, (0, 10, 20), 'objects do not mix';
    @o[1].x = 'z';
    is-deeply @o.map(*.x).List, (0, 'z', 20), 'also after a plain store';
}

{
    my $n = 0;
    class Q { has $!v = 1; method x() is rw { $n++; $!v }; method v() { $!v } }
    my $o = Q.new;
    my &store = -> $v { $o.x = $v };
    is store(3), 3, 'an accessor of the class itself';
    is $o.v, 3, 'stores';
    $o.x = 4;
    is $o.v, 4, 'and stores again';
}
