use Test;

# `require` of a module that exports `MAIN` ran it as the program's
# (RakuLaws). It imports only what it lists.

plan 4;

my $lib = $*TMPDIR.add("mutsu-require-main-$*PID");
$lib.mkdir;
$lib.add('HoldsMain.rakumod').spurt: 'unit module HoldsMain; sub MAIN(*@a) is export { print "MAIN ran" }';
LEAVE { $lib.add('HoldsMain.rakumod').unlink; try { $lib.rmdir.so } }

sub out($code) {
    my $proc = run $*EXECUTABLE, '-I', $lib.absolute, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

is out('require HoldsMain; print "a "'), 'a ', 'a plain require does not run it';
is out('require HoldsMain <&MAIN>; print "a "'), 'a MAIN ran', 'one that lists it does';
is out('use HoldsMain; print "a "'), 'a MAIN ran', 'and so does use';
is out('sub MAIN() { print "own" }; require HoldsMain;'), 'own', 'the MAIN of the program stays';
