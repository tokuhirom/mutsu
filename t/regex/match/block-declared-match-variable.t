use Test;

# A `$/` that a block declares is another variable than the routine's own,
# which needs no declaration.

plan 7;

sub in-loop {
    my $inner;
    for 1 { my $/; 'foo' ~~ /foo/; $inner = ~$/ }
    $inner, $/
}
is in-loop()[0], 'foo', 'a match in the loop sets the `$/` of the loop body';
nok in-loop()[1].defined, 'and not the one of the routine';

sub in-block(&code) {
    'bar' ~~ /bar/;
    my $inner = do { my $/; code(); 'foo' ~~ /foo/; ~$/ };
    $inner, ~$/
}
is in-block({ ; }), ('foo', 'bar'), 'the outer `$/` keeps its match';

sub with-method {
    'bar' ~~ /bar/;
    my $inner;
    { my $/; 'foo'.match(/foo/); $inner = ~$/ }
    $inner, ~$/
}
is with-method(), ('foo', 'bar'), '`.match` too';

sub with-subst {
    'bar' ~~ /bar/;
    my $inner;
    { my $/; my $s = 'foo'; $s ~~ s/foo/x/; $inner = ~$/ }
    $inner, ~$/
}
is with-subst(), ('foo', 'bar'), 'and `s///`';

sub initialized {
    'bar' ~~ /bar/;
    my $inner;
    if 1 { my $/ = 5; $inner = $/; 'foo' ~~ /foo/; $inner ~= $/ }
    $inner, ~$/
}
is initialized(), ('5foo', 'bar'), 'one with an initial value';

{
    'bar' ~~ /bar/;
    { my $/; 'foo' ~~ /foo/ }
    is ~$/, 'bar', 'in a block of the unit';
}
