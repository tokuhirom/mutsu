use Test;

# `@a[0]` of an array without elements names the container the element will
# have. A store of values keeps what it reads now, whatever is written later.
plan 12;

{
    my @source;
    my $bound := @source[0];
    my @list; @list.append((@source[0], 2).List);
    my @several; @several.append(@source[0], 2);
    my @front; @front.prepend((@source[0], 2).List);
    my @repeated = @source[0] xx 2;
    my @assigned = (@source[0], 2).List;
    $bound = 5;
    is-deeply @source, [5], 'the write reaches the element';
    is-deeply @list, [Any, 2], 'append of a List';
    is-deeply @several, [Any, 2], 'append of several values';
    is-deeply @front, [Any, 2], 'prepend of a List';
    is-deeply @repeated, [Any, Any], 'assignment of a repetition';
    is-deeply @assigned, [Any, 2], 'assignment of a List';
}
{
    my %source;
    my $bound := %source<k>;
    my @list; @list.append((%source<k>, 2).List);
    $bound = 5;
    is-deeply @list, [Any, 2], 'append of a List with a missing Hash element';
    is %source<k>, 5, '... which the write creates';
}
{
    my @a;
    @a.append(@a[0] xx 3);
    my $first := @a[0];
    ok $first === Any, 'an array filled from its own missing element';
    $first = 3;
    is-deeply @a, [3, Any, Any], '... has elements of its own';
    @a = ();
    @a.append((@a[0], 1).List);
    my $again := @a[0];
    ok $again === Any, 'the same through a List';
    $again = 4;
    is-deeply @a, [4, 1], '... can be written, too';
}
