use Test;

# A closure or a routine names the `my class` of the scope it is written in,
# although the unit declares a `my class` of the same name (ADR-23781).

plan 14;

my class A { method n { 'unit' } }

my %got;

module M {
    my class A { method n { 'module' } }
    %got<module-statement> = A.n;
    %got<module-closure> = { A.n }();
    %got<module-nested> = { { A.n }() }();
    %got<module-string> = "{A.n}";
    sub named { A.n }
    %got<module-sub> = named();
    our $later = { A.n };
}
is %got<module-statement>, 'module', 'a statement of a module';
is %got<module-closure>, 'module', 'a closure in the module';
is %got<module-nested>, 'module', 'a closure in a closure';
is %got<module-string>, 'module', 'a block in a string';
is %got<module-sub>, 'module', 'a sub of the module';
is $M::later.(), 'module', 'a closure called after the module body';

module N {
    our sub f {
        my class A { method n { 'module sub' } }
        my A $typed .= new;
        A.n, $typed.n, { A.n }, -> { -> { A.n } };
    }
}
my @in-module = N::f();
is @in-module[0], 'module sub', 'a statement of a sub in a module';
is @in-module[1], 'module sub', 'a typed variable there';
is @in-module[2].(), 'module sub', 'a closure of that sub, called after it';
is @in-module[3].().(), 'module sub', 'a closure of the closure';

sub g { my class A { method n { 'sub' } }; -> { A.n } }
is g().(), 'sub', 'a closure of a sub, called after it';

class C { method m { my class A { method n { 'method' } }; -> { A.n } } }
is C.m.(), 'method', 'a closure of a method, called after it';

is A.n, 'unit', 'the class of the unit is untouched';
is { A.n }(), 'unit', 'also in a closure';
