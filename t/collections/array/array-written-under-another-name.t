use Test;

# An Array or a Hash written through a name, a parameter or an element that is
# not its own variable.

plan 8;

subtest 'a hyper step on a parameter' => {
    my @a = 1, 2, 3;
    sub step(@q) { @q»++; 1 }
    step(@a);
    is-deeply @a, [2, 3, 4], '@q»++';
    sub down(@q) { @q»--; @q.elems }
    down(@a);
    is-deeply @a, [1, 2, 3], '@q»--';
    @a = 1, 2;
    my %w = k => @a;
    my $k = 'k';
    %w<k> »+=» 1;
    %w{$k} »*=» 2;
    is-deeply @a, [4, 6], '%w<k> »+=» 1 writes into the array the element holds';
}

subtest 'a bound name keeps the declared type' => {
    my Array $a = [1];
    my $r := $a;
    throws-like { $r = 5 }, X::TypeCheck::Assignment, 'a Scalar bound to an Array variable';
    $r = [4];
    is-deeply $a, [4], '... takes an Array';
    my Hash $h = {};
    my \s = $h;
    throws-like { s = (1, 2) }, X::TypeCheck::Assignment, 'a sigilless name for a Hash variable';
}

subtest 'a shaped array under a sigilless name' => {
    my @a[3] = 1, 2, 3;
    my \p = @a;
    p = 4, 5;
    is @a.shape.join, '3', 'an assignment keeps the shape';
    is-deeply @a[0, 1], (4, 5), '... and stores the items';
    nok @a[2].defined, '... and empties the rest';
    dies-ok { p = 1, 2, 3, 4 }, 'too many items';
}

subtest 'the elements of a shaped array behind another name' => {
    my @a[3] = 1, 2, 3;
    my $r = @a;
    my \p = @a;
    .++ for p;
    is @a.join(','), '2,3,4', 'for p';
    for $r[] { $_ *= 2 }
    is @a.join(','), '4,6,8', 'for $r[]';
    for $r[] <-> $x { $x -= 1 }
    is @a.join(','), '3,5,7', 'for $r[] <-> $x';
    $r.map({ $_++ }).sink;
    p.map(*++).sink;
    is @a.join(','), '5,7,9', '.map';
    my Int @t[2] = 1, 2;
    my \q = @t;
    dies-ok { for q { $_ = 'x' } }, 'the element type is checked';
}

subtest 'a multi-dimensional shaped array behind another name' => {
    my @a[2;2] = (1, 2), (3, 4);
    my $r = @a;
    for $r[] { $_ += 10 }
    is @a[1;1], 14, 'for';
    $r.map({ $_++ }).sink;
    is @a[0;0], 12, '.map';
}

subtest 'an Array has no keys' => {
    my $a = [1, 2];
    my @b = 1, 2;
    dies-ok { $a<z>++ }, '$a<z>++';
    dies-ok { --@b<z> }, '--@b<z>';
    throws-like { $a<z>.push(1) }, Exception, '.push',
        message => 'Type Array does not support associative indexing.';
    is-deeply ($a, @b), ([1, 2], [1, 2]), 'nothing changed';
}

subtest 'a Hash has no positions to bind' => {
    my $h = { a => 1 };
    throws-like { $h[0] := 1 }, X::Bind, '$h[0] := 1';
    is-deeply $h, { a => 1 }, 'nothing changed';
}

subtest 'an element that is the array itself' => {
    my @a = 1, 2;
    @a = @a, 3;
    ok @a[0] === @a, 'the array holds itself';
    nok @a[0] =:= @a, '... in a Scalar';
    my $turns = 0;
    $turns++ for @a[0];
    is $turns, 1, '... which is one item';
}
