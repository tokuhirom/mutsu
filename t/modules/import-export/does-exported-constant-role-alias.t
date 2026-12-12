use Test;
use lib 'roast/packages/Test-Helpers';
use Test::Util;

plan 3;

# `does C` where `C` is an exported constant naming a role composes the role;
# it is not an `is C` pun, even when the module's code mentions the constant
# elsewhere (Wheel's `WheelConvertible`, #21442).
my $dir = make-temp-dir;
$dir.add('lib').mkdir;
$dir.add('lib/WK').mkdir;
$dir.add('lib/WK/Kernel.rakumod').spurt(q:to/MOD/);
    unit module WK::Kernel;
    our role WC is export { method wv { ... } }
    MOD
$dir.add('lib/WKM.rakumod').spurt(q:to/MOD/);
    need WK::Kernel;
    our constant WC is export = WK::Kernel::WC;
    my subset WO of Mu where { $_ ~~ WC };
    MOD
$dir.add('main.raku').spurt(q:to/MAIN/);
    use WKM;
    class Wr does WC { method wv { 'implemented' } }
    say Wr.new.wv;
    say Wr.new ~~ WC;
    MAIN

my $proc = run $*EXECUTABLE, '-I', 'lib', 'main.raku', :cwd($dir), :out, :err;
my @out = $proc.out.slurp(:close).lines;
is @out[0], 'implemented', 'the class implements the role through the alias';
is @out[1], 'True', 'and does the role';
is $proc.exitcode, 0, 'exits cleanly';
