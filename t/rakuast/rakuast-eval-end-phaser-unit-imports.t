use Test;
use experimental :rakuast;
use lib 't/lib';

plan 3;

# An END phaser of an EVAL($ast)'d unit runs at program exit and still calls
# what the unit's own top-level `use` imported (the import sets are closed by
# then).
my @ended;
my $ast = Q[use Issue8214StaticExport; END { @ended.push('end:' ~ static-shadow()) }; 1].AST;
is EVAL($ast), 1, 'the unit runs';
END is-deeply @ended, ['end:imported'], 'its END calls the unit\'s import at exit';

my @later;
my @outer = 1;
EVAL Q[END { @later.push(@outer.join(q[,])) }; 1].AST;
@outer.push(2);
END is-deeply @later, ['1,2'], 'its END sees a later write to the caller binding';
