use Test;

plan 70;

# A block or an anonymous sub with a slurpy parameter packs its surplus
# arguments into an Array of its own, whatever way the call passes them.

{
    my &all = -> *@x { @x };
    for ^2 {
        is-deeply all(), [], 'no argument';
        is-deeply all(1), [1], 'one';
        is-deeply all(1, 'a', 2.5), [1, 'a', 2.5], 'three';
        is-deeply all((1, 2), 3), [1, 2, 3], 'a list is flattened';
        is-deeply all($(1, 2), 3), [$(1, 2), 3], 'an itemized one is not';
        is-deeply all([1, [2, 3]]), [1, [2, 3]], 'the element of an Array is not';
        is-deeply all(1..3), [1, 2, 3], 'a Range';
        is-deeply all((1..3).map(* + 1)), [2, 3, 4], 'a Seq';
        is-deeply all({ a => 1 }), [a => 1], 'a Hash';
    }
}

{
    my &c = -> $a, *@r { "$a:{@r.elems}:@r[]" };
    my @l = 4, 5, 6;
    for ^2 {
        is c(1), '1:0:', 'only the fixed one';
        is c(1, 2, 3), '1:2:2 3', 'a surplus';
        is c(|@l), '4:2:5 6', 'a slip fills both';
        is c(0, @l), '0:3:4 5 6', 'an array argument';
        dies-ok { c() }, 'a missing argument';
    }
}

{
    my &c = -> *@x { @x.push(9); @x.elems };
    my @mine = 1, 2;
    is c(@mine), 3, 'the block pushes to an Array of its own';
    is c(@mine), 3, 'each call has a fresh one';
    is-deeply @mine, [1, 2], "the caller's Array is untouched";
}

{
    my &c = -> *@x { @x[0] = 7; @x[0] };
    my $v = 1;
    my @a = 1, 2;
    is c($v), 7, 'an element is writable';
    is c(|@a), 7, 'and so is one of a slip';
    is $v, 1, "the caller's variable keeps its value";
}

{
    my &keep = -> *@x { -> { @x.join('-') } };
    my @k = keep(1, 2), keep(3);
    is @k[0](), '1-2', 'an inner closure keeps the first call';
    is @k[1](), '3', 'and the second';
}

{
    my &c = sub (*@x, *%o) { "{@x.elems} {%o.elems}" };
    for ^2 {
        is c(1, 2), '2 0', 'no named argument';
        is c(1, :b), '1 1', 'one';
        is c(:a, :b), '0 2', 'only named ones';
    }
}

{
    my &c = -> *%o { %o.elems };
    for ^2 {
        is c(), 0, 'nothing for a slurpy hash';
        is c(:a), 1, 'one named argument';
    }
    dies-ok { c(1) }, 'a positional argument it does not take';
}

{
    my @x = 1, 2, 3;
    my &c = -> *@x { @x.elems };
    c(1);
    is @x.elems, 3, 'a same-named variable outside is not the parameter';
}

{
    # What the body may do with an element depends on what the call passed.
    my &first = -> *@x { @x[0] };
    my &set = -> *@x { @x[0] = 7; @x[0] };
    my &inner = -> *@x { -> { @x[0]++; @x[0] } };
    my &pass = -> *@x { join-all(|@x) };
    my &joined = -> *@x { @x.join(',') };
    my $v = 1;
    my @l = 5, 6;
    for ^2 {
        is first(3, 4), 3, 'the first of two values';
        is first($v, 4), 1, 'of a variable';
        is first(|@l), 5, 'of a slip';
        is first([1, 2], 3), 1, 'of an Array';
        dies-ok { set(3) }, 'nor does it inside the block';
        is set($v), 7, 'one of a variable does';
        is set(|@l), 7, 'and one of a slip';
        is inner($v)(), 2, 'also in an inner closure';
        is pass(1, 2), '1|2', 'the surplus passed on';
        is joined(1, 'b'), '1,b', 'a method with an argument';
    }
    is $v, 1, 'the variable is as it was';
    is-deeply @l, [5, 6], 'and so is the Array';
}
sub join-all(*@a) { @a.join('|') }
