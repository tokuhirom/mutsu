use Test;
use lib $?FILE.IO.parent(3).add('lib');
use ImportedFamily::Exports;
use ImportedFamily::Private;

# `ImportedFamily::Private` declares multis of a name this file has imported
# already, and does not export them: they are no part of what this file sees.

plan 11;

is shared-name(1), 'exported 1', 'the imported candidate answers';
is (try shared-name('s')) // 'none', 'none', 'a private candidate does not';
is &shared-name.candidates.elems, 2, 'the family holds the imported candidates only';
is (1, 2).map(&shared-name).join('|'), 'exported 1|exported 2', 'as a code object';
is EVAL('shared-name(1)'), 'exported 1', 'in an EVAL';
sub from-a-sub { shared-name(3) }
is from-a-sub(), 'exported 3', 'from a routine';

is call-private(1), 'private 1', 'the private family answers its own file';
is call-private('s'), 'private str s', '... with every candidate';
is (try call-private(1.5)) // 'none', 'none', '... and no other';
is call-exported(1), 'exported 1', 'the exporting file calls its own';
is call-exported(True), 'exported bool True', '... with every candidate';
