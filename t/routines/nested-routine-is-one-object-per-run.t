use Test;

# Each run of the scope that declares a `my sub` makes a new code object
# (#24950); every `&name` of that run, closures included, is that object.

plan 31;

sub mk() { my sub f() { 1 }; &f }
nok mk() === mk(), 'two calls, two objects';
nok mk() eqv mk(), '... for eqv too';
nok mk().WHICH eq mk().WHICH, '... and .WHICH';
is (mk(), mk()).unique.elems, 2, '... and .unique';
my $one = mk();
ok $one === $one, 'one object is itself';

sub capturing($x) { my sub f() { $x }; &f }
nok capturing(1) === capturing(1), 'a routine that captures';
sub plain() { sub f() { 1 }; &f }
nok plain() === plain(), 'without `my`';
sub ours() { our sub f() { 1 }; &f }
nok ours() === ours(), '`our`';
sub meth() { my method f() { 1 }; &f }
nok meth() === meth(), 'a method';
sub last-statement() { my sub f() { 1 } }
nok last-statement() === last-statement(), 'the declaration as the value';
class A { method m { my sub f() { 1 }; &f } }
nok A.m === A.m, 'in a method';
my @loop;
for ^2 { my sub f() { 1 }; @loop.push: &f, { &f } }
nok @loop[0] === @loop[2], 'two iterations';
ok @loop[0] === @loop[1](), 'a closure of the first one';
ok @loop[2] === @loop[3](), '... and of the second';

{
    sub pair() { my sub f() { 1 }; (&f, &f) }
    my ($a, $b) = pair();
    ok $a === $b, 'two reads in one run';
    ok $a.WHICH eq $b.WHICH, '... by .WHICH';
}
{
    sub own() { my sub f() { &f }; &f }
    my $f = own();
    own();
    ok $f() === $f, 'its own name inside it';
    ok $f().WHICH eq $f.WHICH, '... by .WHICH';
}
{
    sub sibling() { my sub g() { 1 }; my sub f() { &g }; (&f, &g) }
    my ($f, $g) = sibling();
    sibling();
    ok $f() === $g, 'a routine beside it, after its scope ran again';
}
{
    sub closure() { my sub g() { 1 }; (sub () { &g }, { my $h = { &g }; $h() }, sub { sub { &g } }, &g) }
    my ($a, $b, $c, $g) = closure();
    closure();
    ok $a() === $g, 'a closure';
    ok $b() === $g, 'a closure in a block';
    ok $c()() === $g, 'a closure made later';
}
{
    sub recursive($n) { my sub g() { 1 }; my $a = &g; recursive($n - 1) if $n; $a === &g }
    ok recursive(2), 'the scope runs again inside';
}

sub top() { 1 }
ok &top === &top, 'a routine of the program';
ok { &top }() === &top, '... in a closure';
constant TOP = &top;
ok TOP === &top, '... in a constant';
ok BEGIN { &top } === &top, '... in BEGIN';
nok &top.clone === &top, 'a clone is another object';
nok &top.clone eqv &top, '... for eqv too';
multi two(Int) { 1 }
multi two(Str) { 2 }
nok &two.candidates[0] === &two.candidates[1], 'two candidates';
my @anon = (sub named { 1 }) xx 2;
nok @anon[0] === @anon[1], 'a named sub as an expression';
