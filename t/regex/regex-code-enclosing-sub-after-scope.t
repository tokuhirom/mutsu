use Test;

# The code of a regex calls the routines of the scopes around the literal,
# wherever and whenever it is matched (#23954).

plan 16;

sub v { 'outer' }
my @seen;

sub from-sub { my sub v { 'inner' }; rx/ a { @seen.push(v()) } / }
{
    my $r = from-sub;
    ok 'a' ~~ $r, 'a regex that leaves its routine matches';
    is @seen, 'inner', '... and calls the routine around it';
}

sub from-variable { my &v = { 'variable' }; rx/ a { @seen.push(v()) } / }
{
    my $r = from-variable;
    @seen = ();
    'a' ~~ $r;
    is @seen, 'variable', 'a code variable around it';
}

{
    my $r;
    { my sub v { 'block' }; $r = rx/ a { @seen.push(v()) } / }
    @seen = ();
    'a' ~~ $r;
    is @seen, 'block', 'a sub of a block';
}

sub each-call($n) { my sub v { $n }; rx/ a <?{ v() == 2 }> / }
nok 'a' ~~ each-call(1), 'an assertion, one call';
ok 'a' ~~ each-call(2), '... the next call';

sub interpolated($n) { my sub v { $n }; rx/ ^ $(v()) $ / }
{
    my ($one, $two) = interpolated('1'), interpolated('2');
    ok '1' ~~ $one, 'an interpolated call';
    ok '2' ~~ $two, '... of another call of the routine';
}

sub as-regex { my sub v { 'in.er' }; rx/ <{ v() }> / }
ok 'inner' ~~ as-regex, 'a call that answers a regex';

sub in-closure { my sub v { 'inner' }; -> { 'a' ~~ / a { @seen.push(v()) } / } }
@seen = ();
in-closure()();
is @seen, 'inner', 'a regex in a closure';

# A regex matched by the code of another keeps its own scope.
{
    my $other = / b { @seen.push(v()) } /;
    sub nested { my sub v { 'inner' }; rx/ a { @seen.push(v()); 'b' ~~ $other } / }
    @seen = ();
    'a' ~~ nested;
    is @seen, 'inner outer', 'each regex calls the routine of its own scope';
}

{
    my $g;
    { my sub v { 'block' }; $g = grammar { token TOP { a { @seen.push(v()) } } } }
    @seen = ();
    ok $g.parse('a'), "a grammar's rule";
    is @seen, 'block', '... calls the sub around the grammar';
}
{
    my $g;
    { my &v = { 'variable' }; $g = grammar { token TOP { a { @seen.push(v()) } } } }
    @seen = ();
    $g.parse('a');
    is @seen, 'variable', '... a code variable around it';
}
sub with-builtin { my &v = &uc; rx/ a { @seen.push(v('x')) } / }
@seen = ();
'a' ~~ with-builtin;
is @seen, 'X', 'a code variable that holds a built-in';
is v(), 'outer', 'nothing leaks';
