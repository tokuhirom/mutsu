use Test;

# A routine an `EVAL`'d string declares closes over the variables around the
# `EVAL`, also in a closure that the mainline calls (#24184).

plan 34;

my $x = 3;
my &read = -> $s { my $x = 5; EVAL q[sub m { $x }; m] };
is read(1), 5, 'a sub reads the variable, not an outer one of the name';

my &param = -> $s { EVAL q[sub m { $s }; m] };
is param(7), 7, 'a parameter of the closure';

my &write = -> $s { my $x = 5; EVAL q[sub m { $x++ }; m; m]; $x };
is write(1), 7, 'a sub writes it';
is $x, 3, 'the outer variable is left alone';

my &later = -> $s { my $x = 5; EVAL q[sub m { $x }; $x = 6; m] };
is later(1), 6, 'a later write of the unit is seen';

my &arr = -> $s { my @log; EVAL q[sub m { @log.push(1) }; m]; @log };
is-deeply arr(1), [1], 'an array';

my &hash = -> $s { my %h; EVAL q[sub m { %h<a> = 1 }; m]; %h };
is-deeply hash(1), {a => 1}, 'an element of a hash';

my &hash-all = -> $s { my %h; EVAL q[sub m { %h = a => 1 }; m]; %h };
is-deeply hash-all(1), {a => 1}, 'a whole hash';

my &code = -> $s { my &c = { 9 }; EVAL q[sub m { c }; m] };
is code(1), 9, 'a code variable';

my &klass = { my @log; EVAL(q[my class A { method m { @log.push(1) } }; A.new]).m; @log };
is-deeply klass(), [1], 'a method of a class';

my &klass-write = { my $n = 4; EVAL(q[class B { method m { $n++ } }; B.new]).m; $n };
is klass-write(), 5, 'a method writes it';

my &multi-sub = -> $s { my $x = 5; EVAL q[multi m(Int) { $x++ }; m(1)]; $x };
is multi-sub(1), 6, 'a multi sub';

my &nested = -> $s { my $x = 5; EVAL q[EVAL 'sub m { $x++ }; m']; $x };
is nested(1), 6, 'an EVAL in an EVAL';

my &typed = -> $s { my Int $x = 5; EVAL q[sub m { $x = "a" }; m]; $x };
throws-like { typed(1) }, X::TypeCheck::Assignment, 'the type of the variable holds';

my &own = -> $s { my $x = 5; EVAL(q[my $x = 8; sub m { $x++ }; m; $x]) ~ $x };
is own(1), 95, 'a variable the unit declares itself';

my &upper = -> $s { my $Name = 5; EVAL q[sub m { $Name++ }; m]; $Name };
is upper(1), 6, 'a name in upper case';

my @subs = (1, 5).map(-> $s { my $x = $s; EVAL q[sub m { $x++ }; &m] });
@subs[0]();
is @subs.map({ .() }).join(','), '2,5', 'each call of the closure has its own variable';
{
    my $x = 9;
    is @subs[0](), 3, 'and the variable of a later caller does not matter';
}

# A sub in a package of the EVAL'd text, run by a closure
# (https://github.com/tokuhirom/mutsu/issues/24242).
sub call(&code) { code(1) }
is call(-> $v { EVAL 'my $x = 5; my class P1 { our sub get { $x } }; P1::get()' }), 5,
    'an our sub of a class of the unit reads its variable, in a closure passed on';
is call({ EVAL 'my $x = 5; my grammar P2 { our sub get { $x } }; P2::get()' }), 5, 'in a grammar, in a block';
is call(-> $v { EVAL 'my $x = 5; my class P3 { our sub set { $x = 8 } }; P3::set(); $x' }), 8, 'and changes it';
my &kept = -> $v { EVAL 'my $x = 5; my class P4 { our sub get { $x } }; P4::get()' };
is kept(1), 5, 'in a closure held in a variable';
is (1..3).map(-> $n { call(-> $v { EVAL 'my $x = $n; my class P5 { our sub get { $x } }; P5::get()' }) }), (1, 2, 3),
    'each run has its own variable';

# What the package a routine of the string is written in declares itself is
# nearer than a variable around the `EVAL`.
is call({ my $x = 5; EVAL 'my class O1 { my $x = 7; method m { $x } }; O1.m' }), 7, "a class's own variable";
is-deeply call({ my @x = 5; EVAL 'my class O2 { my @x = 7; method m { @x } }; O2.m' }), [7], 'and an array';
is call({ my $x = 5; EVAL 'my role O3 { my $x = 7; method m { $x } }; my class O4 does O3 { }; O4.m' }), 7,
    "a role's own variable";
is call({ my \x = 5; EVAL 'my role O5 { my \x = 7; method m { x } }; my class O6 does O5 { }; O6.m' }), 7,
    'and one without a sigil';
is call({ my $n = 5; EVAL 'my role O7[$n] { sub f { $n }; method m { f } }; my class A does O7[1] { }; my class B does O7[2] { }; A.m ~ B.m' }),
    '12', "a role's parameter, read by its sub";
is call({ my $x = 5; EVAL 'my role O8[$n] { sub f { $x + $n }; method m { f } }; my class A does O8[1] { }; my class B does O8[2] { }; A.m ~ B.m' }),
    '67', 'beside a variable of the caller';
is call({ my $x = 5; EVAL 'my role O10[:$x] { method m { $x } }; my class A does O10[:x(3)] { }; A.m' }), 3,
    'a named parameter';
is EVAL('class O11 { my $iv = 1; method v { $iv }; my role R[\n] { my $iv = n * 2; method v { $iv } }; method mk($n) { self but R[$n] } }; O11.new.mk(5).v ~ O11.new.v'),
    '101', 'a role in a class, both with the variable';

class Around {
    my $x = 1;
    method near-sub { my $x = 5; EVAL 'sub near { $x }; near' }
    method near-class { my $x = 5; EVAL 'my class Q { method f { $x } }; Q.f' }
    method far-class { EVAL 'my class Q { method f { $x } }; Q.f' }
}
is Around.near-sub, 5, "the caller's variable is nearer than its class's, to a sub";
is Around.near-class, 5, 'to a method';
is Around.far-class, 1, "the class's, when the caller has none";
