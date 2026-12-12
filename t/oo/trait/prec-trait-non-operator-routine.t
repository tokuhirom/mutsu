use Test;
use lib 't/lib';

# `is equiv` / `is tighter` / `is looser` and `is assoc` record `.prec` on any
# routine, not only on one named like an operator (#21405). A routine with no
# operator category gets no `assoc` unless `is assoc` gives one.

plan 11;

my sub op($a, $b) is equiv(&infix:<~>) { }
is-deeply &op.prec, {dba => 'concatenation', prec => 'r='}, 'is equiv on a plain named sub';

my $anon = sub ($a, $b) is equiv(&infix:<~>) { };
is-deeply $anon.prec, {dba => 'concatenation', prec => 'r='}, 'is equiv on an anonymous sub';

my sub t($a) is tighter(&infix:<+>) { }
is-deeply &t.prec, {dba => 'additive', prec => 't@='}, 'is tighter marks the level';

my sub l($a) is looser(&prefix:<->) { }
is-deeply &l.prec, {dba => 'symbolic-unary', prec => 'v:='}, 'is looser marks the level';

my sub a($a) is assoc<right> { }
is-deeply &a.prec, {assoc => 'right'}, 'is assoc alone';

my sub b($a) is equiv(&infix:<~>) is assoc<right> { }
is-deeply &b.prec, {assoc => 'right', dba => 'concatenation', prec => 'r='},
    'is equiv with is assoc';

is-deeply (sub ($a) is assoc<right> { }).prec, {assoc => 'right'}, 'is assoc on an anonymous sub';

my sub n { }
is-deeply &n.prec, {}, 'a routine without traits has an empty .prec';

sub infix:<qq>($a, $b) is equiv(&infix:<~>) { }
is-deeply &infix:<qq>.prec, {assoc => 'left', dba => 'concatenation', prec => 'r='},
    'an operator-named routine still defaults its assoc from its category';

{
    use ExportComputedOpPrec;
    is 1 zz 2 + 3, '1|5', 'an operator a sub EXPORT bound under a computed name parses at its routine\'s .prec';
    is (1 zz 2) ~ 3, '1|23', '... which is concatenation\'s';
}
