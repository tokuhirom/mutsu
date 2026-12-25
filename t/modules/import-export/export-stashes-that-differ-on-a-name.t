use v6;
use lib $*PROGRAM.parent(3).add('lib-export-tag-values');
use Test;

# The `EXPORT::<tag>` stashes of a module may bind one name to different
# things; each import takes its own tag's (#23925).

plan 12;

use TagStashes;
is who, 'std', 'a plain use takes DEFAULT';
is whn(1), 'std1', '... with an argument';

{
    use TagStashes :extended;
    is who, 'ext', 'a tagged use in a block takes the tag';
    is whn(1), 'ext1', '... with an argument';
    is who(), 'ext', '... called with parentheses';
}
is who, 'std', 'outside the block it is the standard one again';

{
    use TagStashes :extended, :DEFAULT;
    is who, 'std', 'the last tag wins';
}
{
    use TagStashes :DEFAULT, :extended;
    is who, 'ext', '... in either order';
}

use TagSubs;
is which() ~ $v, 'stdstd', 'an `our sub` and an `our` scalar of the stash';
{
    use TagSubs :extended;
    is which() ~ $v, 'extext', '... of the tag that the block asked for';
    is only-ext(), 7, 'a name only one stash has';
}
is which() ~ $v, 'stdstd', '... and back outside';
