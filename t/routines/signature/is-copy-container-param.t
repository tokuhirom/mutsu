use Test;

# `@x is copy` is `my @x = argument`, and `%h is copy` is `my %h = argument`:
# the parameter owns a mutable Array or Hash, whatever the argument was (#23229).

subtest 'a Range argument', {
    sub pos(@x is copy) { @x.push(1); @x.join(',') }
    is pos(1..2), '1,2,1', 'positional';
    my $r = 1..3;
    sub store(@x is copy) { @x[1] = 7; @x }
    is-deeply store($r), [1, 7, 3], 'an element store';
    is-deeply $r, 1..3, 'the argument is unchanged';
    sub named(:@x is copy) { @x.push(1); @x.join(',') }
    is named(x => 1..2), '1,2,1', 'named';
    sub fill(@x is copy = 1..3) { @x.push(1); @x.join(',') }
    is fill(), '1,2,3,1', 'a default';
    sub nfill(:@x is copy = 1..3) { @x.push(1); @x.join(',') }
    is nfill(), '1,2,3,1', 'a named default';
    multi m(@x is copy) { @x.push(1); @x.join(',') }
    is m(1..2), '1,2,1', 'a multi';
    sub destructure((@x is copy, $y)) { @x.push($y); @x.join(',') }
    is destructure((1..2, 3)), '1,2,3', 'in a sub-signature';
    sub name(@x is copy) { @x.^name }
    is name('a'..'c'), 'Array', 'the copy is an Array';
    dies-ok { (sub (Int @x is copy) { })(1..2) }, 'a typed parameter still refuses a Range';
}

subtest 'methods', {
    class C {
        method pos(@x is copy)           { @x.push(1); @x.join(',') }
        method named(:@x is copy)        { @x.push(1); @x.join(',') }
        method fill(@x is copy = 1..3)   { @x.push(1); @x.join(',') }
        method nfill(:@x is copy = 1..3) { @x.push(1); @x.join(',') }
        method hash(%h is copy)          { %h<b> = 1; %h.^name ~ %h.elems }
    }
    for ^2 {
        is C.pos(1..2), '1,2,1', 'positional';
        is C.named(x => 1..2), '1,2,1', 'named';
        is C.fill, '1,2,3,1', 'a default';
        is C.nfill, '1,2,3,1', 'a named default';
        is C.hash(set <a>), 'Hash2', 'a Set';
    }
}

subtest 'blocks', {
    my &b = -> @x is copy { @x.push(1); @x.join(',') };
    is b(1..2), '1,2,1', 'a pointy block';
    my @r;
    for (1..2, 3..4) -> @x is copy { @x.push(0); @r.push(@x.join(',')) }
    is-deeply @r, ['1,2,0', '3,4,0'], 'a for loop';
    is-deeply (1..2, 3..4).map(-> @x is copy { @x.push(0); @x.join(',') }).List,
        ('1,2,0', '3,4,0'), 'a map block';
}

subtest 'an endless argument stays lazy', {
    sub f(@x is copy) { @x[0] = 9; @x.is-lazy ~ @x[^4].join(',') }
    is f(1..Inf), 'True9,2,3,4', 'a Range';
    sub g(@x is copy) { @x.^name ~ @x[3] }
    is g((1 ... *)), 'Array4', 'a sequence';
}

subtest 'other Positional and Associative arguments', {
    sub f(@x is copy) { @x.^name ~ @x.elems }
    is f(Buf.new(1, 2)), 'Array1', 'a Buf is one element';
    class P does Positional { method elems { 2 } }
    is f(P.new), 'Array1', 'a Positional that is not Iterable is one element';
    class PI does Positional does Iterable { method iterator { (5, 6).iterator } }
    is f(PI.new), 'Array2', 'an Iterable gives its elements';
    class SA is Array { }
    is f(SA.new(1, 2)), 'Array2', 'an Array subclass gives its elements';
    is f((1..3).Seq), 'Array3', 'a Seq';
    is f((1, 2).map(* + 1)), 'Array2', 'a map';

    sub h(%h is copy) { %h<b> = 1; %h.^name ~ %h.elems }
    is h(bag <a a>), 'Hash2', 'a Bag';
    is h(set <a>), 'Hash2', 'a Set';
    sub nh(:%h is copy) { %h<b> = 1; %h.^name ~ %h.elems }
    is nh(h => BagHash.new(<a a>)), 'Hash2', 'a named BagHash';
}

subtest 'a renamed or destructured parameter', {
    sub inner(:f(:@x) is copy) { @x.push(1); @x.join(',') }
    is inner(f => 1..2), '1,2,1', 'a Range under a renamed key';
    my @o = 1, 2;
    is inner(f => @o), '1,2,1', 'an Array under a renamed key';
    is-deeply @o, [1, 2], '... is copied';
    sub leaf(:f(@x)) { @x.^name }
    is leaf(f => 1..2), 'Range', 'without is copy the Range binds as it is';
    sub hash(:f(:%h) is copy) { %h<b> = 1; %h.^name ~ %h.elems }
    is hash(f => set <a>), 'Hash2', 'a Set under a renamed key';
    sub part((%h, $y)) { %h.^name ~ $y }
    is part((set(<a>), 3)), 'Set3', 'a Set in a sub-signature';
    dies-ok { leaf(f => 1) }, 'an Int is not Positional';
    dies-ok { hash(f => 1) }, 'an Int is not Associative';
}

done-testing;
