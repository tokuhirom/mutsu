use v6;
use Test;

# A blockless `BEGIN` whose statement declares a `my` variable inside an
# expression (`BEGIN %*ENV<X> = (my $f = -> { 42 })()`) declares it in the
# unit, as `BEGIN my $x = EXPR` does, and runs when the parser reaches it
# (#20166). Every expectation is what rakudo prints.

plan 11;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-I', 't/lib', '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close))
}

{
    my %r = run-code(q:to/CODE/);
        BEGIN say (my $x = "begin");
        my $y = ;
        CODE
    is %r<out>, "begin\n", 'it runs before a later syntax error is found';
}

{
    my %r = run-code(q:to/CODE/);
        BEGIN %*ENV<MUTSU_BEGIN_AT_PARSE_TAG> = (my $f = -> { "the BEGIN" })();
        use LoadsReadingBeginEnv;
        say $f();
        CODE
    is %r<out>, "loaded with the BEGIN\nthe BEGIN\n",
        'a later use sees what it did, and the closure it declared stays';
}

BEGIN (my $a = 5).defined;
is $a, 5, 'the variable holds what the BEGIN assigned';

BEGIN %*ENV<MUTSU_T_BEGIN_EXPR> = (my $b = 1);
my &read-b = { $b };
$b = 9;
is read-b(), 9, 'a closure over it sees the program writes';

BEGIN %*ENV<MUTSU_T_BEGIN_EXPR_SUM> = (my $c = 1) + (my $d = 2);
is $c + $d, 3, 'two declarations in one expression';
is %*ENV<MUTSU_T_BEGIN_EXPR_SUM>, 3, 'the expression saw both';

BEGIN %*ENV<MUTSU_T_BEGIN_EXPR_INNER> = (-> { my $inner = 3; $inner })();
is %*ENV<MUTSU_T_BEGIN_EXPR_INNER>, 3, 'a declaration in a closure stays the closure';

BEGIN %*ENV<MUTSU_T_BEGIN_EXPR_UNINIT> = (my $u).raku;
is $u.raku, 'Any', 'one without an initializer holds Any';

BEGIN if (my $q = 3) { }
is $q, 3, 'a declaration in a condition is the unit\'s';

BEGIN %*ENV<MUTSU_T_BEGIN_EXPR_ARRAY> = (my @arr = 1, 2).elems;
@arr.push: 3;
is @arr.raku, '[1, 2, 3]', 'an array declared in the expression';

BEGIN %*ENV<MUTSU_T_BEGIN_EXPR_HASH> = (my %hash = a => 1).elems;
is %hash.raku, '{:a(1)}', 'a hash declared in the expression';
