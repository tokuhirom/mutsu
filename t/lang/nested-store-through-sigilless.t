use Test;

# `S<a><b> = 1` through a sigilless name creates the levels in the variable or
# element the name is bound to.

plan 15;

{
    sub store(\S) { S<a><b> = 3 }
    my %h;
    store(%h<x>);
    is-deeply %h, {x => {a => {b => 3}}}, 'a missing element';
    my $undefined;
    store($undefined);
    is-deeply $undefined, ${a => {b => 3}}, 'a scalar with nothing in it';
    my %direct;
    store(%direct);
    is-deeply %direct, {a => {b => 3}}, 'a hash';
}

{
    sub store(\S) { S[0]<b> = 3; S[1]<c>++; S[2]<d>.push(1) }
    my @a;
    store(@a[1]);
    is-deeply @a, [Any, [{b => 3}, {c => 1}, {d => [1]}]], 'positional levels, ++ and .push';
}

{
    my $x;
    my \name = $x;
    name[1]<b>[0] = 3;
    is-deeply $x, $[Any, {b => [3]}], 'a declared name, three levels';
    my &later = { name[0]<k> = 1 };
    later();
    is-deeply $x[0], ${k => 1}, 'from a closure';
}

{
    my %h;
    my \name := %h<q>;
    name<a>{'b', 'c'} = 1, 2;
    is-deeply %h, {q => {a => {b => 1, c => 2}}}, 'a slice at the end';
}

{
    my @rows = [1, 2], [3];
    for @rows -> \row { row[2][0] = 0 }
    is-deeply @rows, [[1, 2, [0]], [3, Any, [0]]], 'a loop parameter';
}

{
    my $n = 5;
    throws-like { $n<a><b> = 1 }, Exception, message => /'Type Int does not support associative indexing'/,
        'a number has no elements';
    is $n, 5, '... and stays';
    my $s = 'text';
    throws-like { $s<a><b> = 1 }, Exception, message => /'Type Str does not support associative indexing'/,
        'nor has a string';
    my \name = 5;
    throws-like { name<a><b> = 1 }, Exception, message => /'Type Int does not support associative indexing'/,
        '... through a sigilless name';
    sub store($p) { $p<a><b> = 1 }
    throws-like { store($s) }, Exception, message => /'Type Str does not support associative indexing'/,
        '... through a parameter';
    is $s, 'text', '... and the string stays';
}

{
    my Int %typed;
    my \name = %typed;
    throws-like { name<a><b> = 1 }, X::TypeCheck::Assignment, 'the element type is checked';
}
