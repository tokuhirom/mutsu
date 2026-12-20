use Test;
use lib 't/lib-smartmatch-module-term';
use SmTerm;

# A module routine matches against type names its own compunit imported
# (`CArray` from the module's `use NativeCall`) or declared, while an importer
# that never imported them calls it. Each call runs several times, so the
# answers given once the types are remembered are checked too.

plan 7;

my @a = 1e0, 2e0;
my @got = (^3).map({ kind(@a) });
is-deeply @got, ['positional', 'positional', 'positional'], 'a plain Array is no CArray';

@got = (^3).map({ kind(make-num64()) });
is-deeply @got, ['num64', 'num64', 'num64'], 'a CArray[num64]';

@got = (^3).map({ kind(make-int32()) });
is-deeply @got, ['int32', 'int32', 'int32'], 'a CArray[int32]';

@got = (^3).map({ kind(make-local()) });
is-deeply @got, ['local', 'local', 'local'], "an instance of the module's own class";

@got = (^3).map({ kind(42) });
is-deeply @got, ['other', 'other', 'other'], 'an Int';

@got = (^3).map({ fussy('yes') });
is-deeply @got, [True, True, True], 'a class ACCEPTS still answers';

@got = (^3).map({ fussy(['yes']) });
is-deeply @got, [True, True, True], 'and is called for a list too (it stringifies to "yes")';
