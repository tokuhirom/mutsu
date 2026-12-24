use Test;

plan 8;

# `^add_method` with a multi routine: the method calls the whole family.
class V {
    has $.n;
}
multi sub infix:<==>(V:D $a, V:D $b) { $a.n == $b.n }
multi sub infix:<cmp>(V:D $a, V:D $b) { $a.n cmp $b.n }
multi sub info(V:D $a) { 'one ' ~ $a.n }
multi sub info(V:D $a, $b, :$x = 'none') { "two $b $x" }

BEGIN {
    V.^add_method: '==', &[==];
    V.^add_method: 'cmp', &[cmp];
}
V.^add_method('info', &info);

ok V.new(n => 1)."=="(V.new(n => 1)), 'an operator added at BEGIN';
nok V.new(n => 1)."=="(V.new(n => 2)), 'answers for its operands';
is V.new(n => 1).cmp(V.new(n => 2)), Less, 'as a plain method name';
is V.new(n => 4).info, 'one 4', 'the invocant alone';
is V.new(n => 4).info(5), 'two 5 none', 'another candidate';
is V.new(n => 4).info(5, :x<y>), 'two 5 y', 'a named argument';

multi sub listy(V:D $a, @b) { @b.elems }
V.^add_method('listy', &listy);
is V.new.listy([1, 2, 3]), 3, 'a list argument stays one argument';
throws-like { V.new.listy(1) }, X::Multi::NoMatch, 'no candidate';
