use Test;

# A container type named by a trait on an `@`/`%` attribute (#23819).

use NativeCall;

plan 15;

sub nyi($code, $class, $variable) {
    throws-like $code, X::Comp::NYI, $code,
        feature => 'Defaults on compound attribute types',
        message => / "Create/Adapt TWEAK method in class $class, e.g:" .* "$variable := (initial values) unless $variable;" /;
}

nyi 'class B { has @.l is List = 1, 2 }', 'B', '@!l';
nyi 'class B { has %.l is Map = a => 1 }', 'B', '%!l';
nyi 'my class B { has @!l is Array[Int] = 1 }', 'B', '@!l';
nyi 'class T is Array { }; class B { has @.l is T = 1 }', 'B', '@!l';
nyi 'grammar G { has @.l is Array = 1 }', 'G', '@!l';
throws-like 'class { has @.l is Array = 1 }', X::Comp::NYI, 'an anonymous class',
    message => / 'method in class <anon|' \d+ '>, e.g:' /;

lives-ok { EVAL 'my class B { has @.l is rw = 1, 2 }' }, 'an ordinary trait and a default';
is-deeply (EVAL 'my class B { has @.l is List }; B.new(l => (1, 2)).l'), (1, 2), 'no default';

{
    my class B { has @.l is array[int] }
    is-deeply B.new(l => (1, 2)).l, array[int].new(1, 2), 'is array[int]';
}

{
    my constant Alias = Array;
    my class B { has @.l is Alias }
    isa-ok B.new(l => [1, 2]).l, Array, 'a constant that names a type';
    my class S is repr<CStruct> { HAS int32 @.m[2] is CArray }
    is nativesizeof(S), 8, 'is CArray';
}

throws-like 'my class B { has @.l is Foo }', X::Comp::Trait::Unknown, 'a trait that names no type';
throws-like 'my class B { has %.l is Foo = 1 }', X::Comp::Trait::Unknown, 'the same with a default';

{
    my @seen;
    multi sub trait_mod:<is>(Attribute $a, :$Cached!) { @seen.push: $a.name }
    my class B { has @.l is Cached = 1, 2 }
    is-deeply @seen, ['@!l'], 'a capitalized user trait on an array attribute runs';
}

throws-like 'my class P { method !p { } }; P.new!p', X::Method::Private::Unqualified,
    message => "Calling private method 'p' must be fully qualified with the package\ncontaining that private method.";
