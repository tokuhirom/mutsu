use Test;

# `@a»[0]` and `@a.map(*[0])` hand out the elements' containers (#23414).

plan 23;

sub fresh { [1, 2], [3, 4] }

{
    my @a = fresh;
    @a»[0]»++;
    is-deeply @a, [[2, 2], [4, 4]], '@a»[0]»++';
    @a»[*-1]»--;
    is-deeply @a, [[2, 1], [4, 3]], '@a»[*-1]»--';
    my $i = 1;
    @a»[$i]»++;
    is-deeply @a, [[2, 2], [4, 4]], '@a»[$i]»++';
    @a»[0, 1]»++;
    is-deeply @a, [[3, 3], [5, 5]], '@a»[0, 1]»++';
    @a».[0]»++;
    is-deeply @a, [[4, 3], [6, 5]], '@a».[0]»++';
    $_ *= 2 for @a»[1];
    is-deeply @a, [[4, 6], [6, 10]], 'for @a»[1]';
}

{
    my @a = [[1, 2],], [[3, 4],];
    @a»[0]»[1]»++;
    is-deeply @a, [[[1, 3],], [[3, 5],]], '@a»[0]»[1]»++';
}

{
    my $x = [[1, 2], [3, 4]];
    $x»[0]»++;
    is-deeply $x, $[[2, 2], [4, 4]], 'the array in a scalar';
}

{
    my @a = {x => 1}, {x => 3};
    @a»{'x'}»++;
    is-deeply @a, [{x => 2}, {x => 4}], "@a»\{'x'}»++";
}

{
    my @a = fresh;
    my $r = @a»[0];
    $r[0] = 9;
    is-deeply @a, [[9, 2], [3, 4]], 'a stored list writes through';
    my @copy = @a»[0];
    @copy[1] = 0;
    is-deeply @a, [[9, 2], [3, 4]], 'an array holds copies';
}

{
    my @a = fresh;
    @a.map(*[0])»++;
    is-deeply @a, [[2, 2], [4, 4]], '@a.map(*[0])»++';
    @a.map(*.[1])»++;
    is-deeply @a, [[2, 3], [4, 5]], '@a.map(*.[1])»++';
    $_++ for @a.map(*[0]);
    is-deeply @a, [[3, 3], [5, 5]], 'for @a.map(*[0])';
    is @a.map(*[0]).sum, 8, 'a method that reads';
}

{
    my @a = {x => 1}, {x => 3};
    @a.map(*<x>)»++;
    is-deeply @a, [{x => 2}, {x => 4}], '@a.map(*<x>)»++';
}

{
    my @a = fresh;
    is @a»[7].elems, 2, 'a missing element read';
    is-deeply @a, [[1, 2], [3, 4]], 'and not created';
}

{
    my @a = fresh;
    @a»[2]»++;
    is-deeply @a, [[1, 2, 1], [3, 4, 1]], 'a step creates a missing element';
    @a.map(*[0, 1])»++;
    is-deeply @a, [[2, 3, 1], [4, 5, 1]], '@a.map(*[0, 1])»++';
    my %h = a => [1, 2];
    %h»[0]»++;
    is-deeply %h, {a => [1, 2]}, 'the values of a new hash';
    my @b = fresh;
    @b[*;0] = @b[*;0].reverse;
    is-deeply @b, [[3, 2], [1, 4]], 'a slice assigned from its own elements';
}

{
    my @a = fresh;
    @a»[0] »+=» 1;
    is-deeply @a, [[2, 2], [4, 4]], '@a»[0] »+=» 1';
}
