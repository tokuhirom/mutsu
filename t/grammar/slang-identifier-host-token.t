use v6.e.PREVIEW;
use lib 't/lib';
use Test;

# A slang's `identifier` token runs on the slang host where the parser reads a
# routine declaration's name or a bareword term (ADR-15762 slice 5), so a token
# that is a regex with a lookahead works, not only a trailing `?` / `!`.

plan 5;

use IdentifierTokenSlang;

sub really‽($x) { "really $x" }
is really‽('so'), 'really so', 'a name ending in the slang suffix is declared and called';
is (really‽ 'yes'), 'really yes', 'a listop call with that name parses too';

sub plain($x) { $x * 2 }
is plain(21), 42, 'a name without the suffix is unchanged';

my $v = 3;
is $v, 3, 'a sigiled variable does not consult the token';

sub done‽() { 'done' }
is done‽(), 'done', 'a zero-argument call with the suffix';
