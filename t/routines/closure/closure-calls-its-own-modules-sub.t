use lib $?FILE.IO.parent(3).add('lib-closure-own-module-sub').Str;
use Test;
use OwnSubMaker;
use OwnSubCaller;

# A block made in one module and called from another calls the sub its own
# module declares, not a same-named one of the calling module (#24034).
plan 28;

sub quote($s) { "script<$s>" }

for 'first', 'second' -> $round {
    is by-code-var('x'), 'maker<x>', "called as k(...), $round call";
    is by-value('x'), 'maker<x>', "called as \$k(...), $round call";
    is by-shared('x'), 'maker<x>', "a module-level variable, $round call";
    is by-param('x', make-quoter()), 'maker<x>', "a &m parameter, $round call";
    is by-param('x', -> $s { quote($s) }), 'script<x>', "a block of the script, $round call";
    is by-block('x'), 'maker<x>', "a bare block, $round call";
    is by-sub('x'), 'maker<x>', "an anonymous sub, $round call";
    is by-kind(1) ~ by-kind('a'), 'maker intmaker str', "a multi, $round call";
    is with-my('x'), 'maker<x>!', "a block with a my, $round call";
    is nested('x'), 'maker<x>', "a block inside a block, $round call";
    is by-map(<a b>), 'maker<a>,maker<b>', "through map, $round call";
    is then-own('x'), 'maker<x>caller<x>', "the caller's own sub afterwards, $round call";
    is dies-then-own('x'), 'maker<x>caller<x>', "after a block that died, $round call";
    my &k = make-quoter();
    is k('x') ~ quote('x'), 'maker<x>script<x>', "called from the script, $round call";
}
