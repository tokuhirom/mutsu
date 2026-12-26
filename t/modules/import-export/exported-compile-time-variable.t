use Test;
use lib $*PROGRAM.parent(3).add('lib');

# A module's `sub EXPORT` may export variables with a `?` twigil; the unit that
# uses it may name them like any other import (#24545). This file passes under
# both mutsu and raku.

plan 12;

{
    use ExportsCompileTimeNames;

    is $?FOO-X, 42, 'an exported scalar';
    is "<$?FOO-X>", '<42>', '... in a string';
    is @?LIST.join('|'), '1|2', 'an exported array';
    is %?MAP<a>, 1, 'an exported hash';
    is &?CODE(3), 4, 'an exported routine';
    sub inner { $?FOO-X + 1 }
    is inner(), 43, 'an import read in a routine';
    is EVAL('$?FOO-X'), 42, 'an import read by an EVAL';
    throws-like '$?NOT-EXPORTED', X::Undeclared, symbol => '$?NOT-EXPORTED',
        'a name the module does not export is refused in an EVAL';
}

my $program = q:to/END/;
    sub f { use ExportsCompileTimeNames; $?FOO-X }
    print f;
    END
my $lib = $*PROGRAM.parent(3).add('lib').absolute;
is (run $*EXECUTABLE, '-I', $lib, '-e', $program, :out).out.slurp(:close), '42',
    'an import at the start of a routine';

for 'say $?FOO-X',
    '{ use ExportsCompileTimeNames }; say $?FOO-X',
    'say $?FOO-X; use ExportsCompileTimeNames' -> $code {
    my $run = run $*EXECUTABLE, '-I', $lib, '-e', $code, :out, :err;
    $run.out.slurp(:close);
    $run.err.slurp(:close);
    isnt $run.exitcode, 0, "refused: $code";
}
