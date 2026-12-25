use Test;
use MONKEY-SEE-NO-EVAL;

# A List that an EVAL returns reads its elements while the routines and the
# operators of the unit are there.
plan 6;

is-deeply EVAL('sub hundred($a) { $a * 100 }; (^3).map({ hundred $_ }).List'),
    (0, 100, 200), 'a sub of the unit';
is-deeply EVAL('sub infix:<§>($a, $b) { $a * 100 + $b }; (1, 2).map({ $_ § 2 }).List'),
    (102, 202), 'an operator of the unit';
is-deeply EVAL('module EL1 { sub infix:<§>($a, $b) is export { $a * 100 + $b } }; import EL1; (1, 2).map({ $_ § 3 }).List'),
    (103, 203), 'an imported operator';
is-deeply EVAL('module EL2 { our sub f0() is export { 0 }; our sub f1() is export(:one) { 1 } }; import EL2; (^2).grep(-> $i { ::("\&f{$i}").defined }).List'),
    (0,), 'the imported names';
is-deeply EVAL('sub twice($a) { $a * 2 }; ((1, 2).map({ twice $_ }).List, 3)'),
    ((2, 4), 3), 'a List in the returned list';
throws-like { eager EVAL 'sub bad($a) { die "no $a" }; (1, 2).map({ bad $_ }).List' },
    Exception, message => /'no 1'/, 'an exception of the block';
