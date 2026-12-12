use Test;

# A bareword `CORE::Name` is the setting's Name: a core term such as
# `IterationEnd` resolves, and a program's own class is not in the setting
# (#21346).

plan 8;

ok CORE::IterationEnd =:= IterationEnd, 'CORE::IterationEnd is the sentinel term';
ok CORE::Int =:= Int, 'CORE::Int is the core Int';
ok CORE::Nil =:= Nil, 'CORE::Nil is Nil';
ok CORE::X::AdHoc =:= X::AdHoc, 'a nested core type name';
is CORE::Rakudo::Internals.^name, 'Rakudo::Internals', 'a core package';

class Foo { }
ok CORE::Foo =:= Nil, 'a program class is not in the setting';

{
    constant Int = 5;
    ok CORE::Int =:= ::("CORE::Int"), 'a program constant does not shadow CORE::Int';
    is CORE::Int.^name, 'Int', 'CORE::Int stays the core type';
}
