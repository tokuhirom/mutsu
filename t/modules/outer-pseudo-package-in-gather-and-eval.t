use Test;

# `OUTER::` in the body of a `gather`, in a loop used as a term and in an
# `EVAL` counts the scopes the body is written in (#23597).

plan 33;

{
    my $x = 1;
    {
        my $x = 2;
        is (gather { take $OUTER::x }), (2,), 'gather block';
        is (gather { my $x = 3; take $OUTER::x; take $OUTER::OUTER::x }), (2, 1),
            'gather block with a variable of its own';
        is (gather take $OUTER::x), (2,), 'gather with a statement';
        nok (gather for 1..2 { take $OUTER::x })[0].defined,
            'a loop after gather is a scope, and so is the gather';
        is (gather { if 1 { take $OUTER::OUTER::x } }), (2,), 'block inside a gather';
        is (lazy gather { take $OUTER::x })[0], 2, 'lazy gather';

        my $n = 0;
        is (while $n++ < 1 { my $x = 3; $OUTER::x }), (2,), 'while as a term';
        $n = 0;
        is (until $n++ { my $x = 3; $OUTER::x }), (2,), 'until as a term';
        $n = 0;
        is (do while $n++ < 1 { my $x = 3; $OUTER::x }), (2,), 'do while';
        is (do for 1 { my $x = 3; $OUTER::x }), (2,), 'do for';
    }
}

sub in-routine() { my $x = 2; gather { take $OUTER::x } }
is in-routine(), (2,), 'gather block a routine returns';

class InMethod {
    my $x = 1;
    my @y = 1;
    method own    { my $x = 2; gather { take $x } }
    method array  { my @y = 2; gather { take @y[0] } }
    method outer  { my $x = 2; gather { take $OUTER::x } }
    method hidden { my $x = 2; gather { my $x = 3; take $OUTER::x } }
    method writes { my $x = 2; gather { $x++; take $x } }
    method loop   { my $x = 2; my $n = 0; do while $n++ < 2 { $x } }
}
is InMethod.own, (2,), "a gather reads the method's variable, not the class's";
is InMethod.array, (2,), 'the same for an array';
is InMethod.outer, (2,), 'the same through OUTER::';
is InMethod.hidden, (2,), 'the same from under a variable of the gather';
is InMethod.writes, (3,), "a gather writes the method's variable";
is InMethod.writes, (3,), '... each time anew';
is InMethod.loop, (2, 2), 'a loop used as a term';

module InSub {
    my $x = 1;
    our sub parameter($x) { gather { take $x } }
}
is InSub::parameter(4), (4,), "a gather reads the sub's parameter, not the module's variable";

{
    my $x = 1;
    {
        my $x = 2;
        is EVAL('$OUTER::x'), 2, 'EVAL';
        is EVAL('$OUTER::OUTER::x'), 1, 'EVAL, two scopes out';
        is EVAL('my $x = 3; $OUTER::x'), 2, 'EVAL with a variable of its own';
        is EVAL('my $x = 3; if 1 { $OUTER::OUTER::x }'), 2, 'a block in an EVAL';
        is EVAL('sub g { $OUTER::OUTER::x }; g'), 2, 'a sub in an EVAL';
    }
}

sub from-eval($x) { EVAL 'my $x = 7; $OUTER::x' }
is from-eval(3), 3, 'EVAL reads a parameter through OUTER::';

{
    my $x = 1;
    {
        my $x = 2;
        EVAL '$OUTER::x = 5';
        is $x, 5, 'EVAL writes through OUTER::';
    }
    is $x, 1, '... and nothing further out';
    {
        my $x = 2;
        EVAL '$OUTER::OUTER::x = 6';
        is $x, 2, 'a write two scopes out leaves the nearer variable alone';
    }
    is $x, 6, '... and reaches the outer one';
    {
        my $x = 2;
        { my $x = 3; EVAL '$OUTER::OUTER::OUTER::x++' }
        is $x, 2, 'the same three scopes out';
    }
    is $x, 7, '... with an increment';
}

{
    my @x = 1;
    { my @x = 2; EVAL '@OUTER::OUTER::x.push(5)'; is @x, [2], 'a push two scopes out' }
    is @x, [1, 5], '... reaches the outer array';
}
