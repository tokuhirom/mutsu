use Test;

# A hash assignment to a variable of an enclosing scope (a captured or an outer
# `%h`) reads a `.map` the same way as one to a variable of its own scope.

plan 14;

my @rows = ('a', 1), ('b', 2), ('c', 3);
my %outer;

sub call(&c) { c() }

call { %outer = @rows.map({ $_[0] => $_ }) };
is %outer.elems, 3, 'an outer hash is filled from inside a block';
is-deeply %outer<b>, $('b', 2), 'its values are the elements';

call { %outer = @rows.map({ $_[0] => $_[1] }); 1 };
is %outer<c>, 3, 'not as the last statement of the block';

%outer<c> = 30;
is @rows[2][1], 3, 'a write to the hash leaves the source alone';

{
    my @n = 1, 2, 3;
    my %h;
    call { %h = @n.map({ "k$_" => $_ }) };
    %h<k2> = 20;
    is-deeply @n, [1, 2, 3], 'the hash holds copies of the topics';
    @n[0] = 10;
    is %h<k1>, 1, 'and does not follow the source';
}

{
    my @n = 1, 2, 3;
    my @pairs;
    call { @pairs = @n.map({ k => $_ }) };
    is-deeply @pairs.map(*.value).List, (1, 2, 3), 'an outer array gets the Pairs';
    @n[0] = 10;
    is @pairs[0].value, 10, 'whose values are the containers of the elements';
}

{
    my @n = 1, 2, 3, 4;
    my @even;
    call { @even = @n.grep(* %% 2) };
    @even[0] = 20;
    is-deeply @n, [1, 2, 3, 4], 'an outer array filled from a grep holds copies';
}

{
    my $seq = @rows.map({ $_[0] => $_ });
    my %h;
    my $kept = $seq;
    call { %h = $seq.cache };
    is %h.elems, 3, 'a Seq held elsewhere is read';
    is $kept.elems, 3, 'and can be read again';
}

{
    my @n = 1, 2, 3;
    my @seen;
    @n.map({ @seen.push(-> { $_ }); $_ }).eager;
    is @seen.map({ .() }).join(','), '1,2,3', 'each closure keeps the topic of its own call';
    my @twice = @n.map({ my $x = $_; @n.map({ $_ * $x }).sum });
    is-deeply @twice, [6, 12, 18], 'a nested map over the same array';
}

{
    my @n = 1, 2, 3;
    my @p = @n.map({ my \e = $_; k => $_ });
    .value++ for @p;
    is-deeply @n, [2, 3, 4], 'each Pair writes the element of its own call';
}
