use Test;

# A routine's parameter types are checked at compile time, against what the
# unit's `use`s import. A module loaded before that check answers with its
# real export stashes: a symbol code binds into `EXPORT::DEFAULT` is a type
# the importer may name, and a class the module does not export is not
# (#13441; it used to be predicted from the module's source text).

plan 9;

my $lib = $*PROGRAM.parent(3).add('lib-loaded-export-types').absolute;

sub run-unit(Str $code) {
    my $proc = run $*EXECUTABLE, '-I', $lib, '-e', $code, :out, :err;
    ($proc.exitcode, $proc.out.slurp(:close).trim, $proc.err.slurp(:close));
}

my ($status, $out, $err) = run-unit(q:to/CODE/);
    use LoadedExportShapes;
    sub a(Hue $h) { $h.key }
    sub b(Red) { 'red' }
    sub c(Size $s) { $s }
    sub d(Plain $p) { 'plain' }
    sub e(Computed $c) { $c }
    say a(Green), ' ', b(Red), ' ', c(3), ' ', d(Plain.new), ' ', e('x');
    CODE
is $status, 0, 'every exported shape is a valid parameter type';
is $out, 'Green red 3 plain x', 'enum, enum value, constant, class and a code-bound export';

($status, $out, $err) = run-unit(q:to/CODE/);
    use LoadedExportShapes;
    sub t(Internal $t) { 1 }
    say 'compiled';
    CODE
isnt $status, 0, 'a class the module does not export is not an imported type';
like $err, /'Internal'/, 'the error names it';
is $out, '', 'the unit does not run';

($status, $out, $err) = run-unit(q:to/CODE/);
    use LoadedExportShapes :extra;
    sub t(Tagged $t) { 1 }
    say 'compiled';
    CODE
is $out, 'compiled', 'a class exported under the tag the use names';

($status, $out, $err) = run-unit(q:to/CODE/);
    EVAL q:to/INNER/;
        use LoadedExportShapes;
        sub e(Computed $c) { $c }
        say e('in eval');
        INNER
    CODE
is $out, 'in eval', 'a code-bound export inside an EVAL';

($status, $out, $err) = run-unit(q:to/CODE/);
    try EVAL q:to/INNER/;
        use LoadedExportShapes;
        sub t(Internal $t) { 1 }
        say 'compiled';
        INNER
    say $! ?? 'died' !! 'lived';
    CODE
is $out, 'died', 'an unexported class inside an EVAL is not an imported type';
is $status, 0, 'the outer program continues';
