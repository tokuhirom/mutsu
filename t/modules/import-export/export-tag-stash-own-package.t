use Test;
use lib $?FILE.IO.parent(3).add('lib');

# #20846 part 2: `EXPORT::<tag>::` written inside a module is that module's own
# export stash, a `my constant … is export` included; an unsigiled `OUR::`
# key is a package member, not a `$` scalar; and a `my`-scoped exported
# constant is no member of the package stash.

plan 9;

use ExportTagRenameFixture;

is-deeply @ExportTagRenameFixture::all-keys.List, <&tb-f TB_X TB_Y>,
    'EXPORT::ALL:: inside the module lists every export';
is-deeply ExportTagRenameFixture::.keys.grep(* ne '@all-keys').sort.List,
    <&f EXPORT Q X Y TB_Y>.sort.List,
    'the package stash holds the OUR:: entries and only the our-scoped constant';
is ExportTagRenameFixture::<X>, 1, 'OUR::{"X"} stored the constant value';
is ExportTagRenameFixture::<Q>, 5, 'OUR::<Q> stored a sigilless member';
is ExportTagRenameFixture::<&f>(), 2, 'OUR::{"&f"} stored the routine';

module M {
    OUR::{"a"} = 1;
    OUR::<b> = 2;
    our sub g { OUR::<b> }
    our @keys = OUR::.keys.sort;
}
is-deeply @M::keys.List, <&g @keys a b>, 'OUR:: lists unsigiled keys without a $ sigil';
is M::<a>, 1, 'an unsigiled OUR:: key reads back through the package';
is M::g(), 2, 'a routine of the package reads it through OUR::';

module N {
    my constant HIDDEN is export(:t) = 1;
    our constant SHOWN = 2;
}
is-deeply N::.keys.sort.List, <EXPORT SHOWN>, 'a my-scoped exported constant is no package member';
