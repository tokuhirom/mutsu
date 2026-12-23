use Test;

# `@_` and `%_` are lexicals: a routine declared where they are already
# variables reads those instead of taking slurpies of its own (#23158).
plan 27;

{
    sub outer(*@_) { sub inner { @_.elems }; inner }
    is outer(1, 2), 2, 'a nested sub reads the @_ of the sub around it';

    sub sig(*@_) { sub inner { @_.elems }; &inner.signature.raku }
    is sig(1), ':()', '... and takes no parameters';

    sub args(*@_) { my &g = sub { @_.elems }; g(|(1, 2)) }
    dies-ok { args(1) }, '... so arguments are refused';

    sub explicit(*@_) { sub inner() { @_.elems }; inner }
    is explicit(1, 2), 2, 'an empty signature reads the outer @_ too';

    sub param(*@_) { sub inner($x) { @_.elems + $x }; inner(10) }
    is param(1, 2), 12, '... and so does a signature with a parameter';

    sub anon(*@_) { my &g = sub { @_.elems }; g() }
    is anon(1, 2), 2, 'an anonymous sub reads the outer @_';

    sub deep(*@_) { sub mid { sub inner { @_.elems }; inner }; mid }
    is deep(1, 2), 2, 'two routines out';

    sub mixed(*@_) { my $x = sub { sub inner { @_.elems }; inner }; $x() }
    is mixed(7, 8, 9), 3, 'a sub in an anonymous sub';

    sub named(*%_) { sub inner { %_<a> }; inner }
    is named(a => 5), 5, 'a nested sub reads the outer %_';

    sub both(*@_) { sub inner { @_.elems ~ %_<x> }; inner(:x(3)) }
    is both(1, 2), '23', 'an outer @_ and an own %_';

    sub write(*@_) { sub inner { @_.push(9) }; inner; @_.elems }
    is write(1, 2), 3, 'a push reaches the outer @_';

    sub interp(*@_) { sub inner { "@_[]" }; inner }
    is interp(9, 8), '9 8', 'an interpolated read';
}

{
    sub after { my $n = @_; sub inner { @_.elems }; inner }
    is after(1, 2), 2, 'an implicit @_ is declared at its first read';

    sub before { sub inner { @_.elems }; my $n = @_; inner(4) + 10 * $n }
    is before(1, 2), 21, '... so a sub declared before the read has its own';

    sub same(*@_) { sub inner { @_.elems }; inner }
    sub own { sub inner { @_.elems }; inner(1, 2, 3) }
    is same(1) ~ own(), '13', 'equal bodies in different scopes keep apart';
}

{
    sub later(*@_) { sub inner { @_.elems }; &inner }
    my $a = later(1, 2);
    my $b = later(3);
    is $a() ~ $b(), '21', 'a sub that outlives its scope keeps its @_';

    sub block(*@_) { sub inner { { @_.elems }() }; &inner }
    my $c = block(1, 2);
    my $d = block(3);
    is $c() ~ $d(), '21', '... also when a block in it reads';
}

{
    my class M {
        method block   { my &b = { @_.elems }; b(1, 2) }
        method map     { (1, 2).map({ @_.elems }).List }
        method anon    { my $s = sub { @_.elems ~ %_.elems }; $s(1, 2) }
        method cond    { if 1 { @_.elems } }
        method own     { sub inner { %_.elems }; inner(:c) }
        method read    { my $n = %_.elems; sub inner { %_.elems }; inner() + 10 * $n }
        method nested  { sub inner { do { %_.elems } }; inner }
        method written(*%_) { sub inner { %_.elems }; inner }
        method args(*@_)    { my $s = sub { @_.elems ~ %_.elems }; $s() }
    }
    is M.block, 2, 'a block in a method takes its own @_';
    is-deeply M.map, (1, 1), '... passed to map';
    is M.anon, '20', 'and so does an anonymous sub';
    is M.cond, 1, 'and the block of an if';
    is M.own(:a, :b), 1, 'a sub in a method has its own %_';
    is M.read(:a, :b), 22, '... unless the method has read %_ before';
    is M.nested(:a, :b), 2, '... or only a block in the sub reads it';
    is M.written(:a, :b), 2, 'a %_ in the signature is read by the sub';
    is M.args(1, 2, 3, :a), '30', 'an outer @_ and an own %_ in a method';
    is M.args, '00', '... per call';
}
