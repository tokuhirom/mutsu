use Test;
use lib $?FILE.IO.parent(2).add("lib").Str;
use ModuleVariable;

# $?MODULE is the innermost module around the code, not the class or package
# the code is in (#23530).

plan 13;

module Foo::Bar {
    is $?MODULE.^name, "Foo::Bar", "in a module";
    class C {
        is $?MODULE.^name, "Foo::Bar", "in a class of a module";
        is $?PACKAGE.^name, "Foo::Bar::C", "... whose package is the class";
        method m { $?MODULE.^name }
        module Inner { our $name = $?MODULE.^name }
    }
    is C.m, "Foo::Bar", "in a method";
    is $C::Inner::name, "Foo::Bar::C::Inner", "in a module of a class";
    package P { is $?MODULE.^name, "Foo::Bar", "in a package" }
    grammar G { is $?MODULE.^name, "Foo::Bar", "in a grammar" }
    is ::?MODULE.^name, "Foo::Bar", "the ::?MODULE spelling";
}
module M {
    role R { method r { $?MODULE.^name } }
    class K does R { }
    is K.new.r, "M", "in a role's method";
}

is $ModuleVariable::file, "ModuleVariable", "in a unit module";
is $ModuleVariable::In::body ~ "/" ~ In.m, "ModuleVariable/ModuleVariable ModuleVariable::In", "in its classes";
is from-sub(), "ModuleVariable", "in its routines";

is ((1, 2) Zjoined 3, 4).join(",") ~ " " ~ ((1, 2) Xjoined 3).join(",") ~ " " ~ (1 Rjoined 2),
    "1-3,2-4 1-3,2-3 2-1", "an imported operator under Z, X and R";
