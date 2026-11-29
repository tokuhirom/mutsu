use Test;
use experimental :rakuast;
use lib 't/lib';

plan 5;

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

my @slots;
my $slot_ast = Q[my $slot = 7; END { @slots.push($slot) }; $slot].AST;
is EVAL($slot_ast), 7, 'a local slot remains readable after END capture';
END is-deeply @slots, [7], 'the END retains its own unit local';
