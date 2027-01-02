use Test;

# Code made by an `EVAL` holds the variable `&z` of the code around it, not the
# value it had during the `EVAL` (#26017).

plan 41;

{
    my &z = { 1 };
    my $c = EVAL 'sub { z() }';
    &z = { 5 };
    is $c(), 5, 'an anonymous sub';
}
{
    my &z = { 1 };
    my $c = EVAL 'sub { &z() }';
    &z = { 5 };
    is $c(), 5, 'a call through &z';
}
{
    my &z = { 1 };
    my $c = EVAL 'sub { &z }';
    &z = { 5 };
    is $c()(), 5, 'the variable as a value';
}
{
    my &z = { 1 };
    my $c = EVAL '-> { z() }';
    &z = { 5 };
    is $c(), 5, 'a pointy block';
}
{
    my &z = { 1 };
    my $c = EVAL 'sub q { z() }; &q';
    &z = { 5 };
    is $c(), 5, 'a named sub';
}
{
    my &z = { 1 };
    my $c = EVAL 'sub { sub { z() } }';
    &z = { 5 };
    is $c()(), 5, 'a sub in a sub';
}
{
    my &z;
    my $c = EVAL 'sub { z() }';
    &z = { 5 };
    is $c(), 5, 'a variable without a value yet';
}
{
    my &z = { 1 };
    my $c = EVAL 'class InEval { method m { z() } }';
    &z = { 5 };
    is $c.m, 5, 'a method';
}
{
    my &z = { 1 };
    my $c = EVAL 'class WithDefault { has $.x = z() }';
    &z = { 5 };
    is $c.new.x, 5, 'the default of an attribute';
}
{
    my &z = { 1 };
    my $c = EVAL 'sub { &z = { 8 }; z() }';
    &z = { 5 };
    is $c(), 8, 'the code can assign to it';
    is z(), 8, '... and the code around the EVAL sees that';
}
{
    my &z = { 1 };
    EVAL 'module Inner { our sub f { &z = { 8 } } }';
    ::('Inner::&f')();
    is z(), 8, 'an assignment in an our sub, called after the EVAL';
}

my @loop;
for 1..3 -> $i {
    my &z = { $i };
    @loop.push: EVAL 'sub { z() }';
    &z = { $i * 10 };
}
is @loop.map({ $_() }).join(','), '10,20,30', 'each round of a loop has its own';

sub named($i) {
    my &z = { $i };
    my $r = EVAL 'sub q { z() }; &q';
    &z = { $i * 10 };
    $r
}
my ($one, $two) = named(1), named(2);
is $one(), 10, 'the first call of a sub has its own';
is $two(), 20, '... and the second one';

class K {
    my &z = { 1 };
    method make { EVAL 'sub q { z() }; &q' }
    method set { &z = { 7 } }
}
my $of-class = K.make;
K.set;
is $of-class(), 7, 'a variable of a class body';

sub copied(&z is copy) {
    my $c = EVAL 'sub { &z = { 7 }; z() }';
    my @seen = z(), $c(), z();
    &z = { 9 };
    my $d = EVAL 'sub { z() }';
    |@seen, z(), $d()
}
is copied({ 3 }).join(','), '3,7,7,9,9', 'a parameter that is a copy';
is copied({ 4 }).join(','), '4,7,7,9,9', '... in the second call';

sub copied-named(:&z is copy) {
    my $c = EVAL 'sub { &z = { 7 } }';
    $c();
    z()
}
is copied-named(z => { 3 }), 7, 'a named parameter that is a copy';

sub twice(&z is copy) {
    my $c = EVAL q<EVAL 'sub { &z = { 7 } }'>;
    $c();
    z()
}
is twice({ 3 }), 7, 'an EVAL in an EVAL';

sub own(&z is copy) {
    my $c = EVAL 'my &z = { 5 }; sub { &z = { 7 }; z() }';
    $c() ~ z()
}
is own({ 3 }), '73', 'a variable of the EVAL is its own';

sub readonly(&z) {
    my $c = EVAL 'sub { &z = { 7 } }';
    try $c();
    ($!.defined, z()).join(',')
}
is readonly({ 3 }), 'True,3', 'a plain parameter stays read-only';

sub y { 1 }
my $of-sub = EVAL 'sub { &y = { 7 } }';
dies-ok { $of-sub() }, 'a routine cannot be assigned to';
is y(), 1, '... and stays';

{
    my &y = { 2 };
    my $c = EVAL 'sub { y() }';
    &y = { 3 };
    is $c(), 3, 'a variable that hides a sub';
}
is y(), 1, '... leaves the sub alone';

{
    my &z = { 1 };
    EVAL '1';
    my @held = &z, &z;
    &z = { 2 };
    is @held.map({ $_() }).join(','), '1,1', 'a list takes the value, not the variable';
}

{
    my &z = { 1 };
    is (EVAL 'sub z { 2 }; &z, 1')[0](), 2, 'a sub of the EVAL in a list';
    is (EVAL 'sub z { 2 }; my %h = a => &z; %h<a>()'), 2, '... and in a Pair';
    is z(), 1, '... leaves the variable alone';
}
{
    my (&z, &y) := EVAL 'sub z($x) { $x * 2 }; sub y { 1 }; &z, &y';
    is z(5), 10, 'variables bound to the subs of their names';
}

{
    my $q = { 1 };
    my &z := $q;
    my $c = EVAL 'sub { z() }';
    my $k = { EVAL 'sub { z() }' };
    my $d = $k();
    &z := { 81 };
    is $c(), 81, 'a variable that is bound again to other code';
    is $d(), 81, '... also from an EVAL in a closure';
    is $q(), 1, '... leaves what it was bound to alone';
    &z := { 82 };
    is $c() ~ $d(), '8282', '... and once more';
}

{
    my &z = { 1 };
    sub raw(\x) { x.() }
    sub is-raw($x is raw) { $x.() }
    class Taker { method raw(\x) { x.() } }
    is EVAL('sub z { 58 }; raw(&z)'), 58, 'a sub of the EVAL as a raw argument';
    is EVAL('sub z { 58 }; is-raw(&z)'), 58, '... to an `is raw` parameter';
    is EVAL('sub z { 58 }; Taker.raw(&z)'), 58, '... to a method';
    is EVAL('multi z() { 58 }; (1,).map({ raw(&z) })[0]'), 58, '... a multi, in a block';
    EVAL 'sub z { 58 }; try { &z = { 3 } }';
    is z(), 1, 'an assignment to a sub of the EVAL leaves the variable alone';
    is EVAL('raw(&z)'), 1, 'the variable itself as a raw argument';
}
