use Test;
use lib 't/lib';
use PackageMultiNames;

# A `multi` a module declares in its own package and one of the same name in
# the script are two families: each side's calls see only its own (#23058).

plan 22;

multi sub pikk(Int:D $a) { "script $a" }
multi sub pikk(Str:D $a) { "script-str $a" }
multi sub pikk(Rat:D $a) { "script-rat $a" }

is call-int(), 'module 1', 'the module ranks its own candidate';
is call-str(), 'module-str s', 'and the other one';
is call-any(1.5), 'none', "a call only the script's candidate takes fails in the module";
is call-map(), 'module 1,module 2', 'a closure of the module';
is Caller.m, 'module 2', 'a method of the module';
is family()(1), 'module 1', "the module's dispatcher called from the script";
is family().candidates.elems, 2, 'and its candidates';

is pikk(1), 'script 1', 'the script calls its own';
is pikk('s'), 'script-str s', 'and the other one';
is pikk(1.5), 'script-rat 1.5', 'and one the module has no match for';
is &pikk.candidates.elems, 3, "the script's candidates";
is (1, 2).map({ pikk($_) }).join(','), 'script 1,script 2', 'a closure of the script';
is (EVAL 'pikk(1)'), 'script 1', 'an EVAL in the script';

multi sub shared(Str:D $a) { "script-shared $a" }
is shared('x'), 'script-shared x', "the script adds a candidate to an imported family";
is shared(1), 'module-shared 1', 'and still sees the imported one';
is call-shared(1), 'module-shared 1', 'the module sees its own';
is call-shared('x'), 'script-shared x', "and the script's addition to the family it imported";

multi sub infix:<pmn>(Int:D $a, Int:D $b) { "script-op" }
is call-op(), 'module-op', "an operator: the module's";
is (1 pmn 2), 'script-op', "an operator: the script's";

multi sub deep(Int:D $a) { "script-deep $a" }
is call-inner(), 'inner 3', 'a package inside the module';

proto sub protoed(|) { 'script-proto' }
is call-protoed(), 'module-protoed 1', "the script's proto does not take the module's call";

sub plain(Int:D $a) { "script-plain $a" }
is call-plain(), 'module-plain 1', "nor does its plain sub";
