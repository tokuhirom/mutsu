use Test;
use lib 'roast/packages/Test-Helpers';
use Test::Util;

plan 3;

# A wrap of an imported routine is run by a by-name call of it: the chain
# lives on the routine's cell, which `&color` and the call share
# (Grammar::PrettyErrors' `&color.wrap(-> | { "" })` over
# Terminal::ANSIColor's `color`, #21437).
my $dir = make-temp-dir;
$dir.add('lib').mkdir;
$dir.add('lib/WrapImportMod.rakumod').spurt(q:to/MOD/);
    unit module WrapImportMod;
    sub color($x) is export { "C($x)" }
    MOD
$dir.add('main.raku').spurt(q:to/MAIN/);
    use WrapImportMod;
    say color(1);
    &color.wrap(-> | { "" });
    say color(2).raku;
    say &color(3).raku;
    MAIN

my $proc = run $*EXECUTABLE, '-I', 'lib', 'main.raku', :cwd($dir), :out, :err;
my @out = $proc.out.slurp(:close).lines;
is @out[0], 'C(1)', 'unwrapped before the wrap';
is @out[1..2].join(' '), '"" ""', 'a by-name and a &name call run the wrapper';
is $proc.exitcode, 0, 'exits cleanly';
