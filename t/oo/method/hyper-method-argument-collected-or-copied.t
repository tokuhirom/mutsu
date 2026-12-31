use Test;

# Arguments of a hyper method call come in their containers when some method of
# that name takes one. A `+@a` parameter collects them, and an `is copy`
# parameter copies them, all the same.

plan 14;

class Taker { method m(\a) { 1 }; method c(\a) { 1 } }

{
    class Plus { method m(+@a) { @a[0] = 9; @a.elems } }
    my $x = 1;
    is (Plus.new xx 3)>>.m($x), (1, 1, 1), 'a +@a parameter collects a scalar in every call';
    is $x, 1, 'a write to an element of it leaves the scalar alone';
}

{
    class PlusRaku { method m(+@a) { @a.raku } }
    is (PlusRaku.new xx 3)>>.m(1), ('[1]' xx 3), 'a value is collected in every call';
    my $x = [1, 2];
    is (PlusRaku.new xx 3)>>.m($x), ('[[1, 2],]' xx 3), 'an array in a scalar is one element';
    is (PlusRaku.new xx 3)>>.m([1, 2]), ('[1, 2]' xx 3), 'an array of its own gives the elements';
}

{
    class PlusPush { method m(+@a) { @a.push(5); @a.elems } }
    my $x = [1, 2];
    is (PlusPush.new xx 3)>>.m($x), (2, 2, 2), 'a push reaches the collected array';
    is $x, [1, 2], '... and not the array in the scalar';
}

{
    class Copy { method c($a is copy) { $a = 9; $a } }
    my @q = 1, 2;
    is (Copy.new xx 3)>>.c(@q[3]), (9, 9, 9), 'an is copy parameter takes a missing element';
    is @q.elems, 2, 'a write to it does not make the element';
    my %q = a => 1;
    is (Copy.new xx 3)>>.c(%q<z>), (9, 9, 9), 'the same with a missing hash entry';
    is-deeply %q, %(a => 1), '... which is not made';
    is (Copy.new xx 3)>>.c(@q[0]), (9, 9, 9), 'the same with an element that exists';
    is @q, [1, 2], '... which keeps its value';
}

{
    class CopyMulti {
        multi method c(Any:U $a is copy) { $a = 9; 'none' }
        multi method c(Int:D $a is copy) { $a = 9; 'some' }
    }
    my @q = 1;
    (CopyMulti.new xx 3)>>.c(@q[1]);
    is @q.elems, 1, 'a multi candidate with an is copy parameter does not make it either';
}
