use Test;

plan 6;

# The loaded unit a parse-time `use` reads names the variables and constants
# the `use` imports (#17558 plan A.2): what the module's export table lists
# under the `use`'s tags, and what its `sub EXPORT` returned for that `use`.
# An exported enum or class is a type, not a variable. `MUTSU_TRACE=scan`
# names every variable the static scan of the module's source supplies that
# the loaded unit does not, and every one the load gives that the scan
# missed; that is the measurement plan A reads before a compiling parse stops
# scanning.

my $dir = $*TMPDIR.add("loaded-facts-vars-{$*PID}-{now.Int}");
$dir.mkdir;
$dir.add('LoadedVarFamily.rakumod').spurt(q:to/END/);
unit module LoadedVarFamily;
our $scalar is export = 1;
our @array is export = 2, 3;
our %hash is export(:hash) = k => 4;
constant CONST is export = 5;
enum Shade is export <dim bright>;
my class Lex is export { }
END
$dir.add('LoadedHookVars.rakumod').spurt(q:to/END/);
sub EXPORT {
    my $name = 'comp' ~ 'uted';
    Map.new: ('$hooked' => 6, $name => 7)
}
END

sub traced($code) {
    my $proc = run $*EXECUTABLE, "-I$dir", '-e', $code, :out, :err,
        :env(%*ENV, MUTSU_TRACE => 'scan');
    ($proc.out.slurp(:close), $proc.err.slurp(:close))
}

sub gaps($err, $module, $direction) {
    $err.lines.grep(/"{$direction}-only var of $module: "/).map(*.split(': ', 2)[1]).List
}

my ($out, $err) = traced('use LoadedVarFamily; print $scalar, @array, CONST');
is $out, '12 35', 'the module\'s variables and constant import';
is-deeply gaps($err, 'LoadedVarFamily', 'scan'), (),
    'the loaded unit names every variable and constant the scan does';
is-deeply gaps($err, 'LoadedVarFamily', 'load'), (),
    'and no more: the exported enum and class are types';

($out, $err) = traced('use LoadedVarFamily :hash; print %hash<k>');
is $out, '4', 'a tagged variable imports under its tag';
is-deeply gaps($err, 'LoadedVarFamily', 'scan'), (), 'the loaded unit names it for that use';

($out, $err) = traced('use LoadedHookVars; print $hooked, computed');
is-deeply ($out, gaps($err, 'LoadedHookVars', 'load').grep('computed').List), ('67', ('computed',)),
    'a name a sub EXPORT computed comes from the loaded unit alone';

END {
    if $dir.d {
        .unlink for $dir.dir;
        $dir.rmdir;
    }
}
