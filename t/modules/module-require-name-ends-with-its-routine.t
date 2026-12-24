use Test;
use lib 't/lib';
use RequireScopeKinds;

# A `require` in a routine declares the module's name in that routine only.
# Rakudo agrees with every answer here.

plan 8;

is RequireScopeKinds.load, 'RequireScopeInner', 'a method that requires a class sees it';
ok ::("RequireScopeInner") ~~ Failure, '... the mainline does not';
ok RequireScopeKinds.missing, '... nor does another method of the class';
ok scope-missing(), '... nor a sub of the same file';
is scope-load(), 'RequireScopeInner', 'a sub that requires it sees it';
ok ::("RequireScopeInner") ~~ Failure, '... the mainline still does not';

{
    require RequireScopeInner;
    is ::("RequireScopeInner").^name, 'RequireScopeInner', "a block's own `require`";
    ok scope-missing(), "... is not seen by the module's sub";
}
