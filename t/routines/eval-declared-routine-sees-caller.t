use Test;

# A routine an `EVAL`'d string declares closes over the variables around the
# `EVAL`, also in a closure that the mainline calls (#24184).

plan 23;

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
