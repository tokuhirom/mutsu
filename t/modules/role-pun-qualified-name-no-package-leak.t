use Test;
use lib $*PROGRAM.parent(2).add('lib');

plan 3;

# Punning a module's `role MergeOuterBase::Kid` (`.new`, `.^pun`) builds its
# pun class; that class must not make the package `MergeOuterBase` a GLOBAL
# member where the module that declares it is not merged (#20789, ADR-11136).
{
    use MergeOuterBase::Kid;
    MergeOuterBase::Kid.new;
    MergeOuterBase::Kid.^pun;
}
{
    use MergeOuterOther::Kid;
    nok GLOBAL::.keys.grep("MergeOuterBase"), "a pun does not make the package a GLOBAL member";
    throws-like 'MergeOuterBase.^name', X::Undeclared::Symbols,
        'a pun does not leak its qualified name\'s package';
}
nok GLOBAL::.keys.grep(*.contains("\0")), 'no pun class is a GLOBAL stash member';
