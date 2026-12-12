use Test;

# `::("CORE::Name")` resolves Name in the setting, as the bareword
# `CORE::Name` does; a name the setting does not hold is no symbol (#21336).

plan 9;

ok ::("CORE::Int") =:= Int, 'CORE::Int is the core Int';
ok ::("CORE::Str") =:= Str, 'CORE::Str is the core Str';
ok ::("CORE::Nil") =:= Nil, 'CORE::Nil is Nil';
ok ::("CORE::IterationEnd") =:= IterationEnd, 'CORE::IterationEnd is the sentinel';
ok ::("CORE::X::AdHoc") =:= X::AdHoc, 'a nested core type name';
is ::("CORE::&say").name, 'say', 'CORE::&say is the core routine';

class Foo { }
ok ::("CORE::Foo") ~~ Failure, 'a user class is not in the setting';
throws-like { ::("CORE::Int::Foo") }, X::NoSuchSymbol, 'a missing nested name dies';
throws-like { ::("CORE::&nosuch") }, X::NoSuchSymbol, 'a missing routine dies';
