use Test;

# The elements of a lazy array that a listing hands out are its containers.

plan 48;

sub written(&code) {
    my @v = lazy 1..4;
    code(@v);
    @v[^4].List
}

is-deeply written({ for .values { $_ = 9 } }), (9, 9, 9, 9), 'for .values';
is-deeply written({ for .Seq { $_ = 9 } }), (9, 9, 9, 9), 'for .Seq';
is-deeply written({ for .lazy { $_ = 9 } }), (9, 9, 9, 9), 'for .lazy';
is-deeply written({ for .map({ $_ }) { $_ = 9 } }), (9, 9, 9, 9), 'for .map';
is-deeply written({ .map({ $_++ }).eager }), (2, 3, 4, 5), 'a .map that writes';
is-deeply written({ .map(-> $x, $y is rw { $y++ }).eager }), (1, 3, 3, 5), '... with two parameters';
is-deeply written({ for .grep(* > 2) { $_ = 9 } }), (1, 2, 9, 9), 'for .grep';
is-deeply written({ for .kv -> $i, $x is rw { $x = $i } }), (0, 1, 2, 3), 'for .kv';
is-deeply written({ for .pairs { .value = 9 } }), (9, 9, 9, 9), 'for .pairs';
is-deeply written({ for .pairup { .value = 9 } }), (1, 9, 3, 9), 'for .pairup';
is-deeply written({ for .rotor(2) { .[0] = 9 } }), (9, 2, 9, 4), 'for .rotor';
is-deeply written({ for .head(2) { $_ = 9 } }), (9, 9, 3, 4), 'for .head';
is-deeply written({ for .skip(3) { $_ = 9 } }), (1, 2, 3, 9), 'for .skip';
is-deeply written({ .deepmap(*++) }), (2, 3, 4, 5), '.deepmap';

{
    my @v = lazy 1..4;
    for |@v { $_ = 9 }
    is-deeply @v[^4].List, (9, 9, 9, 9), 'for |@v';
}
{
    my @v = lazy 1..4;
    @v>>++;
    is-deeply @v[^4].List, (2, 3, 4, 5), '@v>>++';
}
{
    my @v = lazy 1..4;
    for @v <-> $x, $y { $y = $x }
    is-deeply @v[^4].List, (1, 1, 3, 3), 'a loop with two parameters';
}
{
    my @v = lazy 1..4;
    for @v -> \x, \y { x = 0 }
    is-deeply @v[^4].List, (0, 2, 0, 4), '... that are sigilless';
}

# An array without an end stays lazy.
{
    my @v = lazy 1..*;
    for @v.values { last if $_ > 3; $_ = 9 }
    is-deeply @v[^5].List, (9, 9, 9, 4, 5), 'a loop that leaves a list without an end';
    ok @v.is-lazy, '... which is lazy after it';
    @v.first(* == 5)++;
    is @v[4], 6, '.first';
    @v.values[5] = 0;
    is @v[5], 0, 'an element of .values is assigned';
    my $c := @v.values[6];
    $c = 0;
    is @v[6], 0, '... and bound';
    is-deeply @v.pairup.head(1).List, (9 => 9,), '.pairup.head';
}

# A copy has containers of its own.
{
    my @v = lazy 1..*;
    my @w = @v.values;
    @w[0] = 8;
    is-deeply @v[^2].List, (1, 2), 'an array assigned from .values is a copy';
    is-deeply @w[^2].List, (8, 2), '... that takes a write';
    my @m = @v.map({ $_ });
    @m[1] = 8;
    is-deeply @v[^2].List, (1, 2), '... and so is one from .map';
}

# Attributes.
{
    my class A {
        has @.v = lazy 1..4;
        method step { $_++ for @!v; @!v[^4].List }
        method store { @!v[1] = 7; @!v[^4].List }
    }
    is-deeply A.new.step, (2, 3, 4, 5), 'a loop over an attribute with a lazy default';
    is-deeply A.new.store, (1, 7, 3, 4), 'an assignment to an element of it';
    is-deeply A.new(v => (lazy 5..8)).step, (6, 7, 8, 9), 'a lazy list given to .new';
    ok A.new.v.is-lazy, 'the attribute is lazy';
}

# .pairup of an ordinary array.
{
    my @v = 1..4;
    .value = 9 for @v.pairup;
    is-deeply @v, [1, 9, 3, 9], 'the values of .pairup are containers';
    throws-like { [1, 2, 3].pairup.eager }, X::Pairup::OddNumber, '... and an odd element is refused';
}

# The routine forms read the elements too, whatever holds the array.
{
    class Holder {
        has @.a = lazy 1..5;
        method inside { (map({ $_ }, @!a)[^3], flat(@!a)[^3], grep({ $_ > 1 }, @!a)[^3]) }
    }
    my $h = Holder.new;
    is-deeply map({ $_ }, $h.a)[^3], (1, 2, 3), 'map(&f, $obj.a)';
    is-deeply flat($h.a)[^3], (1, 2, 3), 'flat($obj.a)';
    is-deeply flat($h.a, 9)[^3], (1, 2, 3), 'flat($obj.a, 9)';
    is-deeply $h.inside, ((1, 2, 3), (1, 2, 3), (2, 3, 4)), 'the same in a method, over @!a';
    my @bound := $h.a;
    is-deeply map({ $_ * 2 }, @bound)[^3], (2, 4, 6), 'map over a variable bound to it';

    my @a = 1..Inf;
    is-deeply map({ $_ * 2 }, @a)[^3], (2, 4, 6), 'map over an endless array';
    is-deeply flat(@a, 3)[^3], (1, 2, 3), 'flat over an endless array and a value';
    is-deeply flat(0, @a)[^3], (0, 1, 2), 'flat over a value and an endless array';
    is-deeply (@a, 1).flat[^3], (1, 2, 3), '.flat of a list with an endless array';
    is first(* > 3, @a), 4, 'first';
    is-deeply unique(@a)[^2], (1, 2), 'unique';
}
{
    my @a = lazy 1..5;
    for map({ $_++; $_ }, @a) { last if $_ > 3 }
    is-deeply @a[^5], (2, 3, 4, 4, 5), 'a map(...) callback writes the elements';
    for flat(@a, 3) { $_ = 0; last if $++ }
    is-deeply @a[^3], (0, 0, 4), 'a loop over flat(...) writes the elements';
    for @a.map({ $_ if 1 }) { $_ = 9; last }
    is @a[0], 9, 'a loop over what a .map callback answers writes the element';
    my @later = @a.map({ -> { $_ = 7 } }).head(1);
    @later[0]();
    is @a[0], 7, 'a closure made by a .map callback writes the element';
}
