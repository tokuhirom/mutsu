use Test;
use lib 't/lib';

# An enum whose value list is a lazy Seq (`(^3).map({ ... })`) gets every
# value, as rakudo's does: the list was not iterated, so the enum had none, and
# an importer's bare value fell back to a string (#22053).

plan 7;

sub gen { (^2).map({ "Lzl" ~ $_ }) }
enum LzlKind (gen());
is LzlKind.enums.keys.sort.join(','), 'Lzl0,Lzl1', 'a lazy list gives the enum its values';
is LzlKind::Lzl1.value, 1, 'each value counts from 0';

use EnumFromLazyList;
sub f($v) { $v.WHAT.^name }
is f(EflC), 'EflColor', 'an imported value is the enum value';
is (f EflC), 'EflColor', 'also as a bare listop argument';
is EflB.value, 1, 'with its value';
is [EflA, EflC].map(*.key).join(','), 'EflA,EflC', 'in a list';
ok EflB ?? True !! False, 'a non-zero value is true';
