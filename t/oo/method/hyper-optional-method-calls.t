use Test;

# `».?m`, `».+m` and `».*m` go into nested lists like `».m`, and an Array has
# no element `Nil`.

plan 13;

class A { method m { 7 } }
sub none($) { Nil }

is-deeply [1, [-2, 3]]».?abs, [1, [2, 3]], '».? of a nested Array';
is-deeply (1, (-2, 3))».?abs, (1, $(2, 3)), '».? of a nested List';
is-deeply [A.new, [A.new, A.new]]».?m, [7, [7, 7]], '».? of a method of a class';
is-deeply [A.new, [A.new]]».*m, [(7,), [(7,),]], '».*';
is-deeply [1, [-2, 3]]».+abs, [(1, 1), [(2, 2), (3, 3)]], '».+';
is-deeply [1, [2, 3]]».?elems, (1, 2), 'a nodal method is called on the list';

is-deeply [1, 2]».?no-such, [Any, Any], 'an Array of missing methods';
is-deeply [1, [2, 3]]».?no-such, [Any, [Any, Any]], '... nested';
is-deeply (1, 2)».?no-such, (Nil, Nil), 'a List of missing methods';
is-deeply [1, 2]».&none, [Any, Any], 'a routine that answers Nil';
{
    my Int @a = 1, 2;
    is-deeply (@a».?no-such)[0], Int, 'an Array[Int]';
    my int @n = 1, 2;
    is-deeply @n».?no-such, (Nil, Nil), 'a native array';
    my %h = a => 1;
    is-deeply %h».?no-such, {a => Any}, 'a Hash';
}
