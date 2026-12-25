use v6;
use Test;

# `-c` on a core module that the program itself has loaded: the module's
# `our proto` joined a family whose registration was still deferred (#24104).

plan 2;

my $module = 'modules/Rakudo-Core/lib/NativeCall.rakumod';

if $module.IO.e && $*RAKU.compiler.name eq 'mutsu' {
    my $proc = run $*EXECUTABLE, '-c', $module, :out, :err;
    is $proc.out.slurp(:close).chomp, 'Syntax OK', 'NativeCall passes the syntax check';
    is $proc.err.slurp(:close), '', 'without a panic';
}
else {
    skip 'the core modules of mutsu are not here', 2;
}
