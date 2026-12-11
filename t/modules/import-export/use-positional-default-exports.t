use Test;
use MONKEY-SEE-NO-EVAL;
use lib 't/lib';

plan 6;

dies-ok { EVAL q[use UsePositionalDefaultExports 'first'; ordinary-value()] },
    'a positional import skips DEFAULT on first use';
is EVAL(q[use UsePositionalDefaultExports 'one', 'two'; mandatory-value() ~ ':' ~ hook-value()]),
    'mandatory:one/two', 'MANDATORY and the hook remain available';
dies-ok { EVAL q[use UsePositionalDefaultExports 'again'; ordinary-value()] },
    'a positional import also skips DEFAULT for an already loaded module';
is EVAL(q[use UsePositionalDefaultExports 'explicit', :DEFAULT; ordinary-value() ~ ':' ~ hook-value()]),
    'default:explicit', 'the DEFAULT tag explicitly brings back ordinary exports';
is EVAL(q[use UsePositionalDefaultExports 'custom', :tagged; tagged-value() ~ ':' ~ hook-value()]),
    'tagged:custom', 'an explicit custom tag and the hook both work';
is EVAL(q[use UsePositionalDefaultExports; ordinary-value()]),
    'default', 'a use without positionals still imports DEFAULT';
