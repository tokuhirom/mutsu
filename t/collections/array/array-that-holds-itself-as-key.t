use Test;

# A container that ends up in itself must not send the program into an endless
# recursion.

plan 9;

{
    my @a = 1, 2;
    @a.push: @a;
    my %s{Any};
    %s{@a} = 1;
    is %s.elems, 3, 'an array that holds itself as the keys of a slice';
    my %t := :{ (@a) => 2 };
    is %t{@a}.elems, 3, '... and to look some up';
    is @a.Set.elems, 3, 'its Set';
    is (@a,).Bag.elems, 3, 'its Bag';
}
{
    my @a = 1, 2;
    @a.pairs <<+=<< (1,);
    is-deeply @a, [2, 2], 'a pair without a partner in a hyper assignment keeps its value';
    @a.pairs <</=<< ();
    is-deeply @a, [2, 2], '... also when there are no partners at all';
    my %h = a => 1, b => 1;
    %h.pairs <<+=<< (1,);
    is %h.values.sort.List, (1, 2), '... and for the pairs of a hash';
}
{
    my @a = 1, 2;
    @a[0] := @a[0];
    @a[0] = 5;
    is-deeply @a, [5, 2], 'an element bound to itself';
    my %h = a => 1;
    %h<a> := %h<a>;
    %h<a>++;
    is %h<a>, 2, 'a value bound to itself';
}
