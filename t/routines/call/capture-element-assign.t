use Test;

# An element of a Capture is what was captured: a store into it reaches the
# variable, and a value without a container refuses (#23222).

subtest 'a captured array or hash is list-assigned', {
    my @h = 1, 2, 3;
    my $c = \(@h);
    $c[0] = 7, 8;
    is-deeply @h, [7, 8], 'a list';
    $c[0] = 5;
    is-deeply @h, [5], 'one value';
    my @l = 1, 2;
    $c[0] = @l;
    @l[0] = 9;
    is-deeply @h, [1, 2], 'another array is copied';
    $c[*-1] = 3, 4;
    is-deeply @h, [3, 4], 'an index from the end';
    $c[0] .= reverse;
    is-deeply @h, [4, 3], '.=';
    my %h = a => 1;
    my $d = \(%h, :@h);
    $d[0] = (b => 2);
    is-deeply %h, {b => 2}, 'a hash';
    $d<h> = 1, 2;
    is-deeply @h, [1, 2], 'a named one';
    sub f(|c) { c[0] = 6, 7 }
    f(@h);
    is-deeply @h, [6, 7], 'through a |c parameter';
}

subtest 'a further subscript', {
    my @h = 1, 2;
    my $c = \(@h);
    $c[0][1] = 9;
    is-deeply @h, [1, 9], 'an element';
    $c[0][1]++;
    is-deeply @h, [1, 10], 'an increment';
    $c[0][0] = [1, 2];
    $c[0][0][1] = 3;
    is-deeply @h, [[1, 3], 10], 'two levels down';
    my $v;
    my $d = \($v);
    $d[0]<a> = 8;
    is-deeply $v, ${a => 8}, 'an undefined variable vivifies';
}

subtest 'a captured scalar variable', {
    my $v = [1, 2];
    my $c = \($v);
    $c[0] = 8;
    is-deeply $v, 8, 'the variable is assigned, not the array it held';
    my Int $i = 1;
    my $d = \($i);
    throws-like { $d[0] = 'a' }, X::TypeCheck::Assignment, 'its type is checked';
    $d[0] = Nil;
    is-deeply $i, Int, 'Nil resets it';
}

subtest 'refused', {
    my Int @t = 1;
    my $t = \(@t);
    throws-like { $t[0] = 'a' }, X::TypeCheck::Assignment, 'a wrong element type';
    throws-like { $t[0][0] = 'a' }, X::TypeCheck::Assignment, '... of one element';
    is-deeply @t.List, (1,), 'the array is unchanged';
    my $c = \(3, (1, 2));
    throws-like { $c[0] = 7 }, X::Assignment::RO, 'a bare value';
    throws-like { $c[1] = 7 }, X::Assignment::RO, 'a List';
    throws-like { $c[0][0] = 7 }, X::Assignment::RO, 'an element of a value';
    throws-like { $c[5] = 7 }, X::Assignment::RO, 'no such positional';
    throws-like { $c<a> = 7 }, X::Assignment::RO, 'no such name';
    throws-like { $c[0] := 7 }, X::Bind, 'a bind';
    throws-like { $c<a> := 7 }, X::Bind, 'a bind to a name';
    is-deeply $c, \(3, (1, 2)), 'the Capture is unchanged';
}

done-testing;
