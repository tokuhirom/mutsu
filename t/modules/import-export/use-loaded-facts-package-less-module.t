use Test;

plan 4;

# The loaded unit a parse-time `use` reads names the exports of a module file
# without `unit module`, not only of one with it (#17558 plan A.2). Its
# exports are filed under the package they were declared in, `GLOBAL`, and
# attributed to the module that loaded them. `MUTSU_TRACE=scan` names every
# routine the static export scan supplies that the loaded unit does not, which
# is the measurement plan A reads before a compiling parse stops scanning.

my $dir = $*TMPDIR.add("loaded-facts-pkgless-{$*PID}-{now.Int}");
$dir.mkdir;
$dir.add('PkgLessExports.rakumod').spurt(q:to/END/);
sub pkgless-plain() is export { 1 }
sub pkgless-gather() is export { gather { take 2 } }
sub infix:<pkgless-op>($a, $b) is export { $a * 10 + $b }
END
$dir.add('UnitExports.rakumod').spurt(q:to/END/);
unit module UnitExports;
sub unit-plain() is export { 3 }
END

sub traced($code) {
    my $proc = run $*EXECUTABLE, "-I$dir", '-e', $code, :out, :err,
        :env(%*ENV, MUTSU_TRACE => 'scan');
    ($proc.out.slurp(:close), $proc.err.slurp(:close))
}

my ($out, $err) = traced('use PkgLessExports; print pkgless-plain, pkgless-gather, 1 pkgless-op 2');
is $out, '1212', 'a package-less module\'s exports import';
# The scan also reports the bare category word (`infix`) of an operator it
# saw; that is the scan's artifact, not an export, so only the real names
# are checked.
nok $err ~~ /'scan-only export of PkgLessExports: ' [ 'pkgless-' | 'infix:' ]/,
    'the loaded unit names every one of them';

($out, $err) = traced('use UnitExports; print unit-plain');
is $out, '3', 'a unit module\'s export imports';
nok $err ~~ /'scan-only export of UnitExports: unit-plain'/, 'the loaded unit names it';

END {
    if $dir.d {
        .unlink for $dir.dir;
        $dir.rmdir;
    }
}
