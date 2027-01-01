use Test;

# A `my sub` is a new closure in each call of the routine that declares it, and
# so are its `state` variables, by whatever name it is called.

plan 16;

sub own($x) { my sub h { state $n = 0; $n += $x }; h(); &h }
{
    my &f = own(1);
    my &g = own(5);
    is (f(), f(), g(), g(), f()).join(' '), '2 3 10 15 4', 'its code object goes on with the state of its call';
}
{
    my $f = own(1);
    my $g = own(5);
    is ($f(), $g(), $f()).join(' '), '2 10 3', '... in a scalar';
    is (own(1)(), own(5)()).join(' '), '2 10', '... without a variable';
}

sub init($x) { my sub h { state $n = $x; ++$n }; h(); &h }
{
    my &f = init(1);
    my &g = init(5);
    is (f(), g(), g(), f()).join(' '), '3 7 8 4', 'the initializer runs for each call';
}

sub both($x) { my sub h { state $n = 0; $n += $x }; my &k = &h; h(); k() }
is (both(1), both(5)).join(' '), '2 10', 'another name in the sub is the same closure';

sub around($x) { my sub h { state $n = 0; $n += $x }; sub { h() } }
{
    my &f = around(1);
    my &g = around(5);
    is (f(), f(), g(), g(), f()).join(' '), '1 2 5 10 3', 'a closure that calls it';
}

sub bare { my sub h { state $n = 0; ++$n }; sub { h() } }
{
    my &f = bare();
    f(); f();
    my &g = bare();
    is (g(), f()).join(' '), '1 3', '... of a sub without a parameter';
}

class C { method m($x) { my sub h { state $n = 0; $n += $x }; h(); &h } }
{
    my &f = C.m(1);
    my &g = C.m(5);
    is (f(), g(), f()).join(' '), '2 10 3', 'in a method';
}

sub pair { my $b = 0; my sub h { state @a; @a.push: ++$b; +@a }; (&h, &h) }
{
    my (&f, &g) := pair();
    is (f(), g(), f()).join(' '), '1 2 3', 'two reads of one call are the same closure';
}

sub chain($x) { my sub h { state $n = 0; $n += $x }; h(); my sub i { h() }; sub { i() + h() } }
{
    my &f = chain(1);
    my &g = chain(5);
    is (f(), g(), f()).join(' '), '5 25 9', 'through another sub beside it';
}

sub anon($x) { my sub h { $++ + $x }; sub { h() } }
{
    my &f = anon(1);
    my &g = anon(5);
    is (f(), f(), g(), f()).join(' '), '1 2 5 3', 'an anonymous state variable';
}

sub evalled($x) { my sub h { state $n = 0; $n += $x }; sub { EVAL q[h()] } }
{
    my &f = evalled(1);
    my &g = evalled(5);
    is (f(), g(), f()).join(' '), '1 5 2', 'called in an EVAL in the closure';
}

sub multis {
    my multi h() { state $n = 0; ++$n }
    my multi h(Int $x) { "i" }
    -> { my sub w { h() }; w() }
}
{
    my &f = multis();
    is (f(), f()).join(' '), '1 2', 'a multi called from a sub in the closure';
}

my $runs = 0;
sub once-only { my sub h { once { $runs++ }; $runs }; -> $threaded { $threaded ?? (await start { h() }) !! h() } }
{
    my &f = once-only();
    is (f(True), f(True), f(False)).join(' '), '1 1 1', 'a once runs once for all threads';
    my &g = once-only();
    is (g(False), f(True), g(True)).join(' '), '2 2 2', 'and again for another call of the routine around it';
}

my $ours = 0;
sub declares-our { our sub counted { once $ours++; $ours }; &counted }
{
    my $a = declares-our();
    my $b = declares-our();
    is ($a(), $a(), $b()).join(' '), '1 1 2', 'each clone of an our sub runs its once';
}
