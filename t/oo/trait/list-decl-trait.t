use Test;

# A trait after a list declaration applies to every declared variable:
# `our (%a, %b) is export` (GLib::Raw::Definitions), `is dynamic` (#20473).

plan 8;

use lib 't/lib';
use ListDeclTraitExports;

is-deeply %type-class, %(x => 'X'), 'an exported hash from a group';
is-deeply @origins, ['a'], 'an exported array from a group';
is $count, 2, 'an exported scalar from a group';

{
    use ListDeclTraitExports :extra;
    is $tagged, 'tag', 'is export(:TAG) on a group';
}

package P { our ($x, $y); $x = 3 }
is $P::x, 3, 'a bare our group declares package variables';

{
    my ($a, $b) is dynamic = 5, 6;
    is "$a $b", '5 6', 'is dynamic on a group parses and declares both';
}

throws-like 'my ($p, $q) is export;', X::Comp, 'is export on a my group is refused';

our ($u, $v) is export = 1, 2;
is "$u $v", '1 2', 'a group trait followed by an initializer';
