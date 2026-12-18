use Test;
use lib $?FILE.IO.parent(3).add('lib');

# ADR-22620: a `use` of a module that exports no built-in operator leaves
# the importing scope's operators as they are with no `use`, while a module
# that does export a candidate (directly or through `sub EXPORT`) still has
# it honoured in its own scope only.

plan 12;

use NoOperatorExports;

class Acc {
    has $.x = 3;
    method m($y) { $!x * $y + 1 }
}

my $a = Acc.new;
my $sum = 0;
for ^500 -> $i { $sum += $a.m($i) }
is $sum, 374750, 'method arithmetic under a use with no operator exports';

my @a = 1, 2, 3;
my $t = 0;
for ^300 -> $i { $t = $t + @a[$i % 3] ~ '' }
is $t, 600, 'subscript and concat under the same use';
is plain-helper(21), 42, 'the module routine is imported';

{
    use UseInBlockBuiltinOpCandidates;
    my $p = Pt.new(v => 2) + Pt.new(v => 5);
    is $p.v, 7, 'a block use with an infix:<+> export binds it in the block';
    is (-Pt.new(v => 4)).v, -4, 'and its prefix:<-> export';
    is 1 + 2, 3, 'built-in candidates still answer in that block';
    my $n = 0;
    for ^300 -> $i { $n = $n + $i }
    is $n, 44850, 'a loop in that block adds as before';
}

{
    use HookPlusExport;
    my $p = HookPt.new(v => 1) + HookPt.new(v => 2);
    is $p.v, 3, 'an infix:<+> reached through sub EXPORT binds in the block';
    is 40 + 2, 42, 'and the built-in still answers there';
}

dies-ok { EVAL 'class Q { has $.v }; Q.new(v => 1) + Q.new(v => 1)' },
    'outside those blocks a class instance has no + candidate';

{
    use NoOperatorExports;
    my $s = 0;
    for ^400 -> $i { $s = $s + $a.m($i) * 2 }
    is $s, 479600, 'a block use with no operator exports keeps arithmetic';
    is plain-helper(5), 10, 'and imports the routine';
}
