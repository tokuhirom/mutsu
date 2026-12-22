use Test;
use lib 't/lib';
use SameNamedFamily::ProtoOnly;

# A module that exports only the `proto` of a family: a `multi` the script
# declares joins the family, for the module's calls too (#23071).

plan 8;

multi sub fampx(Str:D $a) { "script $a" }

is fampx('y'), 'script y', "the script calls its own candidate";
is fampx(2), 'mod 2', "... and the module's";
is call-fampx('x'), 'script x', "the module's call reaches the script's candidate";
is call-fampx('z'), 'script z', '... on a repeated call';
is call-fampx(1), 'mod 1', '... and its own';
is fampx-family()('w'), 'script w', "through the module's code value";
is fampx-family().candidates.elems, 2, '... whose candidates are both';
dies-ok { call-fampx(1.5) }, 'a call no candidate takes fails';
