# A constant that a `use` in a module, class or role body binds names what it
# holds: it can be parameterized, and a return type spelled with it is checked
# on every call path.
use lib 't/lib';
use Test;
use BodyImportTypeUser;

plan 17;

for 1, 2, 300 -> $calls {
    my @got;
    @got = mk(3).v, mk("a").^name, (try { bad(3) } // $!.^name), par(), plain(), shadow().raku,
        BodyImportTypeUser::C.m(4).v, (try { BodyImportTypeUser::C.b } // $!.^name),
        (try { BodyImportTypeUser::E.m(1) } // $!.^name), BodyImportTypeUser::E.t
        for ^$calls;
    is-deeply @got, [3, 'BodyImportTypes::Box', 'X::TypeCheck::Return', 'BodyImportTypes::Named[Str]Int',
        'Str', '("a", "died")', 4, 'X::TypeCheck::Return', 'X::TypeCheck::Return', 'Int'],
        "a module body's imported types, call $calls";
}

module Inline {
    use BodyImportTypes;
    is NT[Str].^name, 'BodyImportTypes::Named[Str]', 'in the body of a module';
    our sub typed($x --> BX) { $x }
    our &block = { NT[Int].new.t };
    class In { method m { NT[Int].new.t } }
}
is Inline::block(), 'Int', '... in a closure';
is Inline::In.m, 'Int', '... in a method';
dies-ok { Inline::typed(3) }, '... a return type that does not match';

class Own {
    use BodyImportTypes;
    is NT[Int].^name, 'BodyImportTypes::Named[Int]', 'in the body of a class';
    has $.n = NT[Str].new;
    method m { NT[Int].new.t }
    method b($v --> BX) { $v }
    method c { { NT[Str].new.t }() }
}
is Own.m, 'Int', '... in a method';
is Own.new.n.t, 'Str', '... in a default';
dies-ok { Own.b(1) }, '... a return type that does not match';
is Own.c, 'Str', '... in a closure of a method';

role OwnRole {
    use NativeCall;
    method m { CArray[num64].new(1e0, 2e0).elems }
    method p { Pointer[int32].^name }
}
is OwnRole.new.m, 2, 'NativeCall in a role body';
is OwnRole.new.p, 'NativeCall::Types::Pointer[int32]', '... its Pointer';
class Outer { method m { try { EVAL 'NT[Int]' }; $!.defined } }
ok Outer.m, 'the import ends with the body';

{
    my class NT { method n { 'own' } }
    sub own-type(--> NT) { NT }
    is own-type().n, 'own', 'a class of an imported name after such a body';
    is own-type().^name, 'NT', '... under its own name';
}
