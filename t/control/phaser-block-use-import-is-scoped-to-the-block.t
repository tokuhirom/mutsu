use v6;
use Test;

# A `use` in a `BEGIN { ... }` or `INIT { ... }` block imports into that block
# only, as in any block (#20312): a later `my proto sub skip` of the unit is no
# redeclaration of Test's `skip`. This holds whether the `BEGIN` runs at parse
# time or in the BEGIN-time prologue, and for a `use` nested in a `do` block
# of a `BEGIN`. A statement-form `BEGIN use M;` still imports into the
# enclosing scope. Every expectation is what rakudo prints.

plan 6;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close) ~ $proc.err.slurp(:close)
}

my $own-skip = 'my proto sub skip(Mu, |) {*}; my multi sub skip($n, +values) { "mine $n" }; say skip(1, 2);';

for (
    'BEGIN { use Test; 1 };', 'a BEGIN block, run at parse time',
    'BEGIN my $x = do { use Test; 1 };', 'a do block in a declaring BEGIN',
    'BEGIN { { use Test; 1 } };', 'a block nested in a BEGIN',
    'my $k = 1; BEGIN { $k = EVAL "2" }; BEGIN { use Test; 1 };', 'a BEGIN run in the prologue',
    'INIT { use Test; 1 };', 'an INIT block',
) -> $prefix, $what {
    is run-code($prefix ~ ' ' ~ $own-skip), "mine 1\n", "$what: its import ends with it";
}

is run-code('BEGIN use Test; plan 1; ok 1, "x";'), "1..1\nok 1 - x\n",
    'a statement-form BEGIN use imports into the enclosing scope';
