use Test;
use lib 't/lib';

# A `use lib` of literal paths is applied when the parser reaches it, so a
# `BEGIN` after it may run at parse time (ADR-17558 §7.12), and a `use` after
# that `BEGIN` then loads at parse time too. A `BEGIN` that reads `$*REPO`, the
# chain the `use lib` extends, still sees the path. Checked against rakudo.

my $sees-lib;
BEGIN $sees-lib = $*REPO.repo-chain.map(*.Str).join(' ').contains('t/lib');

BEGIN { plan 3 }

use ParseTimeDeclaratorSlang;

class Greeter {
    counted hello { 'hi' }
}

ok $sees-lib, 'a BEGIN reading $*REPO after a literal use lib sees the path';
is Greeter.hello, 'hi', 'a slang used after a BEGIN that follows the use lib is active';
is Greeter.^find_method('hello').count, 1, 'and its action worked on the installed method';
