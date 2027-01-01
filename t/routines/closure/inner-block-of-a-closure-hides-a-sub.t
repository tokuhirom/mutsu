use Test;

# In the body of a closure, `&q` in an inner block that declares `q` is the
# block's routine, and the outer one again past the block (#26024).

plan 17;

# Each case is a program of its own: the routines are the unit's.
sub prints($code, $expected, $name) {
    is run($*EXECUTABLE, '-e', $code, :out).out.slurp(:close), $expected, $name;
}

my $outer = 'sub q($x = 0) { "T$x" }; ';
my $inner = 'my sub q($x = 0) { "B$x" }; ';
prints $outer ~ '-> { { ' ~ $inner ~ 'my &f = &q; print f(1) }; my &f = &q; print f(2), q() }()',
    'B1T2T0', 'a bare block';
prints $outer ~ '(^2).map({ for ^2 { my &f = &q; print f(1); ' ~ $inner ~ '}; print q }).eager',
    'B1B1T0B1B1T0', 'a loop in a map, which declares it at its end';
prints 'our ' ~ $outer ~ '-> { if 1 { print (1, 2).map(&q).join; sub q($x = 0) { "B$x" } }; my &f = -> $p = q() { $p }; print f() }()',
    'B1B2T0', 'an our sub, and an if block';
prints 'my multi sub q($x = 0) { "T$x" }; -> { my &a = &q; { my multi sub q(Int $x) { "B$x" }; my &f = &q; print f(1), q(1) }; print a(1) }()',
    'B1B1T1', 'multis';
prints $outer ~ 'await start { { ' ~ $inner ~ 'my &f = &q; print f(1) }; my &f = &q; print f(1) }',
    'B1T1', 'a thread';
prints $outer ~ '-> { { our sub q($x = 0) { "B$x" }; my &f = &q; print f(1) }; print &q(2) }()',
    'B1T2', 'an our sub of the block';
prints $outer ~ '-> { { ' ~ $inner ~ 'print (1, 2)>>.&q.join }; print (1, 2)>>.&q.join }()',
    'B1B2T1T2', 'a hyper method call';
prints $outer ~ '-> { { ' ~ $inner ~ 'my &f = { &q }; print f()(1) }; print { &q }()(2) }()',
    'B1T2', 'a closure in each';
prints 'my regex r { a }; -> { { my regex r { b }; print ~("ab" ~~ &r), ~("ab" ~~ /<r>/) }; print ~("ab" ~~ &r), ~("ab" ~~ /<r>/) }()',
    'bbaa', 'a regex';

my $op = 'sub infix:<§>($a, $b) { "T$a$b" }; ';
my $own = 'my sub infix:<§>($a, $b) { "B$a$b" }; ';
prints $op ~ '-> { { ' ~ $own ~ 'print [§] 1, 2, 3 }; print [§] 1, 2 }()', 'BB123T12', 'a reduction';
prints $op ~ '-> { { ' ~ $own ~ 'my &f = &infix:<§>; print f(1, 2) }; my &f = &infix:<§>; print f(1, 2) }()',
    'B12T12', 'the code object of an operator';
prints $op ~ '-> { { ' ~ $own ~ 'print ((1, 2) X§ (3, 4)).join }; print ((1, 2) X§ (3, 4)).join }()',
    'B13B14B23B24T13T14T23T24', 'a cross';

# A `multi` of a block hides an imported sub, for the subs beside it too.
my $import = 'module E { sub q($x = 0) is export { "ex$x" } }; import E; ';
my $ended = '{ sub q($x = 0) { "a$x" }; print q }; my multi sub q($x = 0) { "B$x" }; ';
prints $import ~ '-> { ' ~ $ended ~ 'my sub w { q(2) }; print w() }()', 'a0B2', 'a sub in a closure';
prints $import ~ '{ ' ~ $ended ~ 'my sub w { q(2) }; print w() }', 'a0B2', 'a sub in a block';
prints $import ~ '-> { ' ~ $ended ~ 'my &w = { q(2) }; print w() }()', 'a0B2', 'a closure in a closure';
prints $import ~ 'sub z { ' ~ $ended ~ 'my sub w { q(2) }; print w() }; z', 'a0B2', 'a sub in a sub';
prints $import ~ '-> { my multi sub q($x = 0) { "B$x" }; my &w = { q(2) }; print w() }()', 'B2', 'without an ended block';
