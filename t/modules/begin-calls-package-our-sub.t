use v6;
use Test;

# A package whose body declares only closed `our sub`s is made at parse time,
# its routines installed in its stash, so a later BEGIN calls one by its
# qualified name at parse time, as on rakudo (ADR-20414 B1, #20166). A
# trailing syntax error shows that the BEGIN ran before the parse finished.

plan 7;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

is run-code('package Q { our sub x { 7 } }; BEGIN say Q::x(); 1 +;'), "7\n",
    'a top-level package';
is run-code('module M { our sub x($n) { $n * 2 } }; BEGIN say M::x(21); 1 +;'), "42\n",
    'a module, with an argument';
is run-code('sub f { package Q { our sub x { 7 } }; BEGIN say Q::x() }; 1 +;'), "7\n",
    'a package of a routine';
is run-code('package Q { our sub x { 1 }; our sub y { 2 } }; BEGIN say Q::x() + Q::y(); 1 +;'), "3\n",
    'two routines of one package';

my $pkg;
sub packages { package P { our sub x { 7 } }; BEGIN $pkg = P::x() }
is $pkg, 7, 'the value the BEGIN computed';
is P::x(), 7, 'the program calls the routine the package adopted';

my $code;
package R { our sub y { 'r' } }
BEGIN $code = &R::y;
is $code(), 'r', 'the routine the BEGIN took is callable at run time';
