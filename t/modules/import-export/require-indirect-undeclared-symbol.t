use Test;
use lib $?FILE.IO.parent(3).add('lib-require-indirect-undeclared');

# A computed `require ::($n)` of a file that loads but declares no `$n`
# (#22572, DB::Xoos's `(try require ::($n)) === Nil` probe). rakudo throws
# `No such symbol` when the value is used, leaves no `$n` package behind,
# and keeps a sunk `require ::($n);` statement quiet.

plan 5;

my $n = 'RequireIndirect22572::Mod';

my $r = (try require ::($n));
ok $r === Any, 'try require ::($n) yields nothing';
like ~$!, /'No such symbol'/, 'the failure says No such symbol';
ok (try ::($n)) === Nil, 'no stub package is left under the name';

require ::($n);
pass 'a sunk require statement stays quiet';

my $calls = 0;
class Probe22572 {
    submethod TWEAK {
        $calls++;
        self does ::('RequireIndirect22572::Other')
            unless (try require ::($n)) === Nil;
    }
}
Probe22572.new;
is $calls, 1, 'the probe does not recurse into itself';
