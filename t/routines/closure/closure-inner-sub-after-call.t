use Test;

# A routine's own `my sub` leaves with the call, also when the body runs EVAL
# or returns a gather: an outer sub of the name is not hidden, and what
# outlives the call keeps the sub of its own activation (#23864).

plan 24;

my sub v { 'outer' }
my multi m(1) { 'outer' }

sub closure-eval($n) { my sub v { "inner$n" }; -> { EVAL 'v()' } }
{
    my ($one, $two) = closure-eval(1), closure-eval(2);
    is v(), 'outer', 'a closure that runs EVAL: the outer sub is not hidden';
    is $one(), 'inner1', '... and the EVAL finds the sub of its call';
    is $two(), 'inner2', '... of each call';
}

sub gathering($n) { my sub v { "inner$n" }; gather { take v(); take { v() }() } }
{
    my ($one, $two) = gathering(1), gathering(2);
    is v(), 'outer', 'a gather';
    is-deeply $one.List, ('inner1', 'inner1'), '... pulls the sub of its call';
    is-deeply $two.List, ('inner2', 'inner2'), '... of each call';
}

sub named-tail { my sub v { 'inner' }; EVAL '1'; sub named { v() } }
{
    my &named = named-tail;
    is v(), 'outer', 'a named sub as the value of the body';
    is named(), 'inner', '... calls its sibling';
}

sub named-eval($n) { my sub v { "inner$n" }; sub named { EVAL 'v()' }; &named }
{
    my (&one, &two) := named-eval(1), named-eval(2);
    is v(), 'outer', 'a named sub that runs EVAL';
    is one() ~ two(), 'inner1inner2', '... finds the sibling of its call';
}

sub eval-closure($n) { my sub v { "inner$n" }; EVAL '-> { v() }' }
{
    my ($one, $two) = eval-closure(1), eval-closure(2);
    is v(), 'outer', 'a closure made by an EVAL';
    is $one() ~ $two(), 'inner1inner2', '... keeps the sub of the call';
}

sub eval-sub { my sub v { 'inner' }; EVAL 'sub q { v() }; &q' }
{
    my &q = eval-sub;
    is v(), 'outer', 'a sub made by an EVAL';
    is q(), 'inner', '... keeps it too';
}

sub recursive { my sub v($n) { $n ?? v($n - 1) !! 'inner' }; EVAL '1'; -> { v(3) } }
{
    my $c = recursive;
    is v(), 'outer', 'a sub that calls itself';
    is $c(), 'inner', '... still does after the call';
}

sub counting { my $n = 1; my sub v { $n++ }; EVAL '1'; -> { v() } }
{
    my ($one, $two) = counting, counting;
    is ($one(), $one(), $two()).join(' '), '1 2 1', 'each call has its own variables';
    is v(), 'outer', 'the outer sub is not hidden';
}

sub multis { my multi m(2) { 'inner' }; -> { EVAL 'm(2)' } }
{
    my $c = multis;
    is (try m(2)) // m(1), 'outer', 'a multi';
    is $c(), 'inner', '... is found by the EVAL';
}

class C { method made { my sub v { 'inner' }; EVAL '1'; -> { v() } } }
{
    my $c = C.made;
    is v(), 'outer', 'a method';
    is $c(), 'inner', '... whose closure keeps the sub';
}

{
    my $c;
    { my sub v { 'block' }; $c = -> { EVAL 'v()' } }
    is v(), 'outer', 'a block';
    is $c(), 'block', '... whose sub an EVAL finds after it';
}
