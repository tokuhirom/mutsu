use v6;
use Test;

plan 3;

# A role's only method and a class's multi method of the same name do not mix:
# rakudo refuses the class (#23160).
throws-like q:to/CODE/, Exception, message => /"Cannot have a multi candidate for 'describe' when an only method is also in the package 'ClassOverride'"/,
    role RoleDefault { method describe() { 'role' } }
    class ClassOverride does RoleDefault {
        multi method describe(::?CLASS:D:) { 'class' }
    }
    CODE
    'a class multi beside a role only method';

# A multi method replaces the role's multi of the same signature.
role MultiDefault {
    multi method describe() { 'role' }
}

class MultiOverride does MultiDefault {
    multi method describe() { 'class' }
}

is MultiOverride.new.describe, 'class', 'the class multi overrides the role default';
is MultiOverride.^find_method('describe').candidates.elems, 1,
    'the replaced role method is not left as an ambiguous candidate';
