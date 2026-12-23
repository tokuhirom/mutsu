use Test;
use lib $?FILE.IO.parent(3).add('lib').Str;

# A module exports a class `AliasHead`, whose full name is
# `AliasHeadClass::AliasHead`. A name such as `AliasHead::Nested::twice` still
# means the module `AliasHead::Nested` (#23391).

plan 11;

use AliasHeadClass;

is AliasHead.^name, 'AliasHeadClass::AliasHead', 'the short name is the class';

# loaded at run time, below the import of the class
{
    require AliasHeadUser;
    is AliasHeadUser::double(4), 8, 'a routine a hook exports by its full name';
    is AliasHeadUser::save(1), 'nested 1', 'and one that a core routine shares its name with';
}

{
    use AliasHead::Nested;
    is twice(3), 6, 'a routine imported in the same scope';
    is AliasHead::Nested::twice(3), 6, 'a call by the full name';
    is &AliasHead::Nested::twice.name, 'twice', 'the routine by its full name';
    is &::('AliasHead::Nested::twice')(5), 10, 'and by a computed one';
    is $AliasHead::Nested::answer, 42, 'a scalar of the package';
    is-deeply @AliasHead::Nested::list, [1, 2], 'an array of it';
    is AliasHead::Nested::Inner.new.m, 'inner', 'a class of it';
    is ::('AliasHead::Nested').^name, 'AliasHead::Nested', 'the package by a computed name';
}
