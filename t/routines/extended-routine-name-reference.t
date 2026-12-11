use Test;

plan 8;

sub tagged:kind<x> { 'angle' }
sub tagged:none { 'bare' }
sub tagged:index<3> { 'computed' }
sub decorated:kind<x> ($value) { $value + 1 }
module RefPackage {
    our sub tagged:kind<x> { 'qualified' }
}

is &tagged:kind<x>.name, 'tagged:kind<x>', 'a code reference includes the angle adverb';
is &tagged:none.name, 'tagged:none', 'a code reference includes a bare adverb';
is &tagged:index(1 + 2).(), 'computed', 'a parenthesized value names the referenced routine';
is &RefPackage::tagged:kind<x>.(), 'qualified', 'a qualified code reference includes the adverb';
is tagged:kind<x>(), 'angle', 'a parenthesized call uses the extended name';
is tagged:none, 'bare', 'an extended name also works in a bare call';
is (decorated:kind<x> 9), 10, 'an extended name accepts listop arguments';
is &infix:<+>.(3, 4), 7, 'operator code references still use their own syntax';
