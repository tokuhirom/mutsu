use v6;
use Test;

# A multi-dimensional subscript hands out the element containers to a hyper
# operator, to a method and to `.=`.

plan 28;

sub fresh { [[1, 2], [3, 4]] }

{
    my @a = fresh;
    @a[0;0] .= succ;
    is-deeply @a, [[2, 2], [3, 4]], '.= of one element';
    is (@a[1;1] .= succ), 5, 'answers the new value';
    is-deeply @a, [[2, 2], [3, 5]], 'which is stored';
    my $i = 0;
    @a[$i++;0] .= succ;
    is $i, 1, 'an index with a side effect is evaluated once';
    is @a[0;0], 3, 'and names one element';
    my %h = a => {x => 1};
    my $k = 'x';
    %h{'a';$k} .= map(* + 1);
    is %h<a><x>, 2, '.= of an associative subscript';
}

{
    my @a = fresh;
    is-deeply (@a[*;0]»++).List, (1, 3), '@a[*;0]»++ answers the old values';
    is-deeply @a, [[2, 2], [4, 4]], 'and steps the elements';
    @a[0;*]»++;
    is-deeply @a, [[3, 3], [4, 4]], '@a[0;*]»++';
    @a[(0, 1);0]»--;
    is-deeply @a, [[2, 3], [3, 4]], '@a[(0, 1);0]»--';
    @a[0, 1;0]»--;
    is-deeply @a, [[1, 3], [2, 4]], '@a[0, 1;0]»--';
    @a[*;1]>>.++;
    is-deeply @a, [[1, 4], [2, 5]], '@a[*;1]>>.++';
    @a[*;0]>>.=succ;
    is-deeply @a, [[2, 4], [3, 5]], '@a[*;0]>>.=succ';
    @a[*;0] .= reverse;
    is-deeply @a, [[3, 4], [2, 5]], '@a[*;0] .= reverse assigns the list';
}

{
    my @a = [[1, 2], [3, 4]], [[5, 6], [7, 8]];
    @a[*;1;0]»++;
    is-deeply @a, [[[1, 2], [4, 4]], [[5, 6], [8, 8]]], 'three dimensions';
}

{
    my %h = a => {x => 1}, b => {x => 2};
    %h{*;'x'}»++;
    is-deeply %h, {a => {x => 2}, b => {x => 3}}, '%h{*;"x"}»++';
}

{
    my @a = fresh;
    @a[*;0].map({ $_++ }).eager;
    is-deeply @a, [[2, 2], [4, 4]], '@a[*;0].map';
    @a[0;*].map({ $_ = 0 }).eager;
    is-deeply @a, [[0, 0], [4, 4]], '@a[0;*].map';
    @a[0..1;1].map({ $_ += 1 }).eager;
    is-deeply @a, [[0, 1], [4, 5]], '@a[0..1;1].map';
    is @a[*;0].sum, 4, 'a method that reads: sum';
    is @a[*;1].max, 5, 'max';
    is-deeply @a[*;1].reverse.List, (5, 1), 'reverse';
    is-deeply @a[*;0].Array, [0, 4], 'Array';
    my @copy = @a[*;0].Array;
    @copy[0] = 99;
    is @a[0;0], 0, 'the copy is not the elements';
}

{
    my @a = fresh;
    @a[*;0] = (7, 8).reverse;
    is-deeply @a, [[8, 2], [7, 4]], 'a Seq assigned to a slice';
    @a[*;1] = (7, 8).map(* + 1);
    is-deeply @a, [[8, 8], [7, 9]], 'and the Seq of a .map';
}

# A target without element slots is read.
{
    my @a = <a b>, <c d>;
    sub count(\list) { list.elems }
    is count(@a.map({ $_ })[*;*]), 4, 'a slice of a Seq as an argument';
    is @a.map({ $_ })[*;1].join(','), 'b,d', 'and as an invocant';
}
