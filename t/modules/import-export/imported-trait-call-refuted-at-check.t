use v6;
use Test;

# A call to a routine whose imported trait leaves its signature as written is
# refuted when the unit is compiled, before anything runs, as on rakudo
# (#20097; C15's imported-trait case is gone).

plan 3;

my $lib = $*PROGRAM.parent(3).add('lib').absolute;

my $refuted = run($*EXECUTABLE, "-I$lib", '-e',
    'use BeginTimeRoutineTrait; say "ran"; sub f(Int $x) is noop { }; f("a")',
    :out, :err);
is $refuted.out.slurp(:close), '', 'nothing runs';
like $refuted.err.slurp(:close), /'Calling f(Str) will never work'/,
    'the call is refuted at compile time';

my $binds = run($*EXECUTABLE, "-I$lib", '-e',
    'use BeginTimeRoutineTrait; sub f(Int $x) is noop { $x }; say f(3)',
    :out, :err);
is $binds.out.slurp(:close), "3\n", 'a call the signature binds runs';
