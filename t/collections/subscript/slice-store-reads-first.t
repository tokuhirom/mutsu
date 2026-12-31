use Test;

# A slice store reads all its values before it writes the first element, and
# stores each as an element store does.

plan 26;

class O { has %.m; has @.l; method s { %!m<x><a b> = %!m<x><b>, %!m<x><a> } }

{
    my $o = O.new(m => {a => 1, b => 2}, l => (1, 2, 3));
    $o.m<a b> = $o.m<b>, $o.m<a>;
    is-deeply $o.m, {a => 2, b => 1}, 'a swap through an accessor';
    ($o.m<a>, $o.m<b>) = $o.m<b>, $o.m<a>;
    is-deeply $o.m, {a => 1, b => 2}, 'the same as a list assignment';
    $o.l[0..*] = $o.l[2], $o.l[1], $o.l[0];
    is-deeply $o.l, [3, 2, 1], 'a range slice';
    throws-like { $o.m{*} = 5 }, Exception, 'an accessor and {*}',
        message => /'non-deterministic'/;
}
{
    my $o = O.new(m => {x => {a => 1, b => 2}});
    $o.s;
    is-deeply $o.m, {x => {a => 2, b => 1}}, 'inside a method';
}
{
    my @a = [1, 2], [3, 4];
    @a[0][0, 1] = @a[0][1], @a[0][0];
    is-deeply @a, [[2, 1], [3, 4]], 'a nested array';
    @a[0, 1; 0] = @a[1; 0], @a[0; 0];
    is-deeply @a, [[3, 1], [2, 4]], 'a multi-dimensional slice';
    my @d = [[1, 2], [3, 4]],;
    @d[0][0][0, 1] = @d[0][0][1], @d[0][0][0];
    is-deeply @d, [[[2, 1], [3, 4]],], 'two levels down';
}
{
    my @a = 1, 2;
    sub f { @a }
    f()[0, 1] = f()[1], f()[0];
    is-deeply @a, [2, 1], 'the answer of a sub';
    f()[0, 1] = 5;
    is-deeply @a, [5, Any], 'a missing value';
    is-deeply (f()[0, 1] = 5, 6, 7), (5, 6), 'answers what was stored';
    f()[0, (1, 2)] = 7, (8, 9);
    is @a.elems, 3, 'a nested index list';
}
{
    my Int @a = 1, 2;
    sub f { @a }
    f()[0, 1] = 5;
    is-deeply @a.List, (5, Int), 'a typed array gets its default';
    throws-like { f()[0, 1] = 5, 'x' }, X::TypeCheck, 'and checks each value';
    my %h is default(7) = a => 1;
    sub g { %h }
    g()<a b> = 5;
    is %h<b>, 7, 'a hash with a default';
    g()<a> = Nil;
    is %h<a>, 7, 'Nil resets one element';
}
{
    my int @a = 1, 2;
    sub f { @a }
    f()[0, 1] = 5;
    is-deeply @a.List, (5, 0), 'a native array';
    throws-like { f()[0] = Nil }, X::TypeCheck, 'refuses Nil';
    is-deeply @a.List, (5, 0), 'and is left alone';
}
{
    my %b is BagHash = a => 1;
    sub f { %b }
    f()<a b> = 5, 2;
    is %b<b>, 2, 'a BagHash';
    my %h = a => 1;
    sub g { %h }
    g(){'a', ('b', 'c')} = 1, 2, 3;
    is %h.elems, 2, 'a list among the keys of a hash is one key';
    is %h{$('b', 'c')}, 2, 'with the value at its position';
}
{
    class K does Associative { has %.d; method AT-KEY($k) is rw { %!d{$k} } }
    class P does Positional  { has @.d; method AT-POS($k) is rw { @!d[$k] } }
    my $k = K.new;
    my $p = P.new;
    sub k { $k }
    sub p { $p }
    k()<a b> = 5, 6;
    is-deeply $k.d, {a => 5, b => 6}, 'an object with AT-KEY';
    p()[0, 1] = 5, 6;
    is-deeply $p.d, [5, 6], 'an object with AT-POS';
    k()<a> = 7;
    is $k.d<a>, 7, 'one key of it';
}
{
    my @a = [1, 2, 3],;
    @a[0][0, 1, 2] = 4 .. *;
    is-deeply @a, [[4, 5, 6],], 'endless values';
}
