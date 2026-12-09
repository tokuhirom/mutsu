use v6;
use Test;

# A plain code variable (`my &g`) is a Callable-typed container a parse-time
# BEGIN reaches, at the top level or in a routine, as on rakudo (ADR-20414,
# #20166). A trailing syntax error shows that the BEGIN ran before the parse
# finished.

plan 11;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

is run-code('my &g; BEGIN say &g.^name; 1 +;'), "Callable\n",
    'it holds its type object at BEGIN time';
is run-code('my &g; BEGIN { &g = { 7 }; say g() }; 1 +;'), "7\n",
    'a top-level BEGIN assigns it and calls it';
is run-code('sub f { my &h; BEGIN { &h = { 3 }; say h() } }; 1 +;'), "3\n",
    'so does one in a routine';
like run-code('my &g; BEGIN try { &g = 5; CATCH { default { say .message } } }; 1 +;'),
    /'expected Callable but got Int'/, 'it checks what is assigned to it';

my &top;
BEGIN &top = { 'top' };
is top(), 'top', 'the program calls what the BEGIN assigned';
&top = { 'later' };
is top(), 'later', '... and may assign it again';

my $later = 1;
my &reads;
BEGIN &reads = { $later };
$later = 10;
is reads(), 10, 'a closure the BEGIN assigned sees the program writes';

sub code-var { my &g; BEGIN &g = { 7 }; g() }
is code-var(), 7, 'a routine calls what its BEGIN assigned';
is code-var(), 7, '... on every call';

sub routine-named { }
throws-like { &routine-named = (my $ran = 'rhs') }, X::Assignment::RO,
    'a routine name is still read-only';
my $ran;
try { &routine-named = ($ran = 'rhs') }
is $ran, 'rhs', '... after its right-hand side ran';
